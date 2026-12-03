#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
# 1. Setup ---------------------------------------------------------------------
#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -

# NOTE: See DESCRIPTION for library dependencies and R/setup.R for
# variables used in each pipeline stage

# Start the stage timer
tictoc::tic.clearlog()
tictoc::tic("Ingest")

# Load libraries, helpers, and recipes from files
purrr::walk(list.files("R/", "\\.R$", full.names = TRUE), source)

# Load additional dev R libraries (see README#managing-r-dependencies)
suppressPackageStartupMessages({
  library(DBI)
  library(igraph)
  library(noctua)
})

# Adds arrow support to speed up ingest process.
noctua_options(unload = TRUE)

# Establish Athena connection
AWS_ATHENA_CONN_NOCTUA <- dbConnect(
  noctua::athena(),
  s3_staging_dir   = "s3://ccao-athena-results-us-east-1/",
  region_name      = "us-east-1",
  rstudio_conn_tab = FALSE
)


#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
# 2. Define Functions ----------------------------------------------------------
#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -

# Ingest-specific helper functions for data cleaning, etc.

# Create a dictionary of column types, as specified in ccao::vars_dict
col_type_dict <- ccao::vars_dict %>%
  distinct(var_name = var_name_model, var_type = var_data_type) %>%
  drop_na(var_name)

# Mini-function to ensure that columns are the correct type
recode_column_type <- function(col, col_name, dictionary = col_type_dict) {
  col_type <- dictionary %>%
    filter(var_name == col_name) %>%
    pull(var_type)
  switch(col_type,
    numeric = as.numeric(col),
    character = as.character(col),
    logical = as.logical(as.numeric(col)),
    categorical = as.factor(col),
    date = lubridate::as_date(col)
  )
}

# Mini function to deal with arrays
# Some Athena columns are stored as arrays but are converted to string on
# ingest. In such cases, we either keep the contents of the cell (if 1 unit),
# collapse the array into a comma-separated string (if more than 1 unit),
# or replace with NA if the array is empty
process_array_column <- function(x) {
  purrr::map_chr(x, function(cell) {
    if (length(cell) > 1) {
      paste(cell, collapse = ", ")
    } else if (length(cell) == 1) {
      as.character(cell) # Convert the single element to character
    } else {
      NA # Handle cases where the array is empty
    }
  })
}

# Flag each sale of a PIN that happened within a set number of years of the
# PIN's previous sale (params$input$quick_resale_years). These quick resales
# are mostly homes that were bought, fixed up, and sold again. `sales` is a
# data frame of sale dates by PIN
flag_quick_resales <- function(sales) {
  sales %>%
    # Only look at sales more than 30 days back, so that a duplicate recording
    # of the same sale does not count as the previous sale
    mutate(cutoff_date = last_sale_date - days(30)) %>%
    left_join(
      sales %>% select(meta_pin, prior_sale_date = last_sale_date),
      by = join_by(meta_pin, closest(cutoff_date > prior_sale_date))
    ) %>%
    mutate(
      last_sale_quick_resale = coalesce(
        as.numeric(last_sale_date - prior_sale_date) / 365.25 <
          params$input$quick_resale_years,
        FALSE
      )
    ) %>%
    select(-c(cutoff_date, prior_sale_date))
}

# Add two features that describe the most recent prior sale of each PIN: the
# number of years between a date and that sale, bounded by
# params$input$years_since_last_sale, and whether that sale was a quick resale
# (0 if there is no prior sale). `sales` is a data frame of sale dates by PIN,
# as returned by flag_quick_resales(), and `as_of` is the date to look back from
add_last_sale_features <- function(data, sales, as_of) {
  bounds <- params$input$years_since_last_sale
  data %>%
    mutate(
      as_of_date = as_date({{ as_of }}),
      # Only look at sales more than 30 days back. For the training data, this
      # excludes the sale itself and any duplicate recordings of it
      cutoff_date = as_of_date - days(30)
    ) %>%
    left_join(
      sales,
      by = join_by(meta_pin, closest(cutoff_date > last_sale_date))
    ) %>%
    mutate(
      meta_sale_years_since_last_sale = pmin(
        as.numeric(as_of_date - last_sale_date) / 365.25,
        # A home can't go longer without a sale than it has existed, so the
        # value is never more than the age of the home
        as.numeric(as_of_date - make_date(char_yrblt)) / 365.25,
        bounds$max,
        na.rm = TRUE
      ) %>%
        pmax(bounds$min),
      meta_sale_last_sale_was_quick_resale = as.numeric(
        coalesce(last_sale_quick_resale, FALSE)
      )
    ) %>%
    select(-c(as_of_date, cutoff_date, last_sale_date, last_sale_quick_resale))
}


#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
# 3. Pull Data -----------------------------------------------------------------
#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
message("Pulling data from Athena")

# Pull the training data, which contains actual sales + attached characteristics
# from the residential input view. Earlier years are included to help calculate
# lagged features.
#
# Many of these columns come from our sales validation workflow. Some notes
# about these columns:
#
# - `sv_is_outlier` combines our algorithmic sales validation flags with
#   findings from human review to produce a final boolean outlier decision.
#   It is never null, even when a sale has not been flagged or reviewed.
#
# - `sv_outlier_reason` is a verbose explanation of the decision behind
#   `sv_is_outlier`. If a sale has not been flagged or reviewed, it will be
#   null.
#
# - `sv_outlier_reason{N}`, where 1 <= N <= 3, are three columns that we query
#   directly from the output of our algorithmic sales validation pipeline,
#   recording the reasons why the pipeline flagged the sale as an outlier.
#   The names of these columns are somewhat confusing given their similarity to
#   the `sv_outlier_reason` column, but they are important for backwards
#   compatibility. Since `sv_is_outlier` factors in findings from reviewers in
#   addition to this algorithmic pipeline, this field may not match up
#   intuitively with the boolean decision in `sv_is_outlier`.
#
# - `sv_review_json` is a JSON string storing the raw findings from sale review.
#   Its schema is not guaranteed to have a consistent structure, so it's not
#   useful for serious analysis or programming tasks. However, since the field
#   is intended to act only as an archival record of the exact state of the
#   review findings  at the point in time of a given model run, we think it is
#   preferable for the field to have a simple-but-maintainable format instead of
#   a sophisticated-but-complex format. (This kind of archival record is
#   important because it is theoretically possible that a sale may get
#   re-reviewed between model runs, in which case the review tables in our
#   data lake would not exactly match the review data that existed at the
#   time of a historical model run.)
tictoc::tic("Training data pulled")
training_data <- dbGetQuery(
  conn = AWS_ATHENA_CONN_NOCTUA, glue("
  SELECT
      sale.sale_price AS meta_sale_price,
      sale.sale_date AS meta_sale_date,
      sale.doc_no AS meta_sale_document_num,
      sale.deed_type AS meta_sale_deed_type,
      sale.seller_name AS meta_sale_seller_name,
      sale.buyer_name AS meta_sale_buyer_name,
      sale.is_outlier AS sv_is_outlier,
      sale.outlier_reason AS sv_outlier_reason,
      sale.flag_outlier_reason1 AS sv_outlier_reason1,
      sale.flag_outlier_reason2 AS sv_outlier_reason2,
      sale.flag_outlier_reason3 AS sv_outlier_reason3,
      sale.flag_run_id AS sv_run_id,
      CASE
        WHEN sale.has_review
          THEN review_json
      END AS sv_review_json,
      res.*
  FROM model.vw_card_res_input res
  INNER JOIN default.vw_pin_sale sale
      ON sale.pin = res.meta_pin
      AND sale.year = res.year
  WHERE CAST(res.year AS int)
      BETWEEN CAST({params$input$min_sale_year} AS int) -
        {params$input$n_years_prior}
      AND CAST({params$input$max_sale_year} AS int)
  AND sale.deed_type IN ('01', '02', '05')
  AND NOT sale.is_multisale
  AND NOT sale.sale_filter_same_sale_within_365
  AND NOT sale.sale_filter_less_than_10k
  AND NOT sale.sale_filter_deed_type
  ")
)
tictoc::toc()

# Pull the date of every residential sale of $10K or more prior to the lien
# date. This is used to calculate the years since each PIN's last sale and
# whether that sale was a quick resale. Unlike the training data, it goes back
# as far as our sales data does (around 2000) and is not filtered by deed type
# or sales validation outcome
tictoc::tic("Sale history data pulled")
sale_history <- dbGetQuery(
  conn = AWS_ATHENA_CONN_NOCTUA, glue("
  SELECT DISTINCT
      sale.pin AS meta_pin,
      DATE(sale.sale_date) AS last_sale_date
  FROM default.vw_pin_sale sale
  WHERE sale.sale_price >= 10000
  AND sale.class LIKE '2%'
  AND sale.class != '299'
  AND sale.sale_date < DATE '{params$assessment$date}'
  ")
) %>%
  mutate(last_sale_date = as_date(last_sale_date)) %>%
  flag_quick_resales()
tictoc::toc()

# Pull all ADDCHARS/HIE data. These are Home Improvement Exemptions (HIEs)
# stored in the legacy (AS/400) data system
tictoc::tic("HIE data pulled")
hie_data <- dbGetQuery(
  conn = AWS_ATHENA_CONN_NOCTUA, glue("
  SELECT *
  FROM ccao.hie
  ")
)
tictoc::toc()

# Save HIE data for use in report generation
hie_data %>%
  write_parquet(paths$input$hie$local)

# Pull all residential PIN input data for the assessment and prior year. We will
# only use the assessment year to run the model, but the prior year can be used
# for report generation
tictoc::tic("Assessment data pulled")
assessment_data <- dbGetQuery(
  conn = AWS_ATHENA_CONN_NOCTUA, glue("
  SELECT *
  FROM model.vw_card_res_input
  WHERE year BETWEEN '{as.numeric(params$assessment$data_year) - 1}'
    AND '{params$assessment$data_year}'
  ")
)
tictoc::toc()

# The neighborhood codes for these pins are incorrect before 2026.
# Unfortunately this leads to a random neighborhood from the North Tri getting
# included in reporting and exports for a South Tri modeling year. Because this
# is an iasWorld data issue and can't be corrected for 2025 since it's locked
# for editing, we've decided to hard-code these corrections into the pipeline
# for now. This code should be removed for assessment year 2027 modeling.
assessment_data <- assessment_data %>%
  mutate(
    meta_nbhd_code = case_when(
      meta_pin == "30172130150000" ~ "37061",
      meta_pin == "15024050110000" ~ "33020",
      TRUE ~ meta_nbhd_code
    )
  )

# Save both years for report generation using the characteristics
assessment_data %>%
  write_parquet(paths$input$char$local)

# Save only the assessment year data to use for assessing values
assessment_data <- assessment_data %>%
  filter(year == params$assessment$data_year)

# Pull neighborhood-level land rates ($/sqft), as calculated by Valuations
tictoc::tic("Land rate data pulled")
land_nbhd_rate_data <- dbGetQuery(
  conn = AWS_ATHENA_CONN_NOCTUA, glue("
  SELECT *
  FROM ccao.land_nbhd_rate
  WHERE year = '{params$assessment$year}'
  ")
)
tictoc::toc()

# Close connection to Athena
dbDisconnect(AWS_ATHENA_CONN_NOCTUA)
rm(AWS_ATHENA_CONN_NOCTUA)


#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
# 4. Home Improvement Exemptions -----------------------------------------------
#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
message("Adding HIE data to training set")

# HIEs need to be combined with the training data such that the training data
# uses the characteristics at the time of sale, rather than the un-updated
# characteristics used for assessment. See GitHub wiki for more information:
# https://github.com/ccao-data/wiki/blob/master/Residential/Home-Improvement-Exemptions.md # nolint

# Convert legacy data to sparse representation with 1 active row per HIE year.
# NOTE: ONLY join to non-multicard PINs, since HIEs cannot be matched when there
# are multiple cards
hie_data_training_sparse <- hie_data %>%
  ccao::chars_sparsify(
    pin_col = pin,
    year_col = year,
    town_col = qu_town,
    upload_date_col = qu_upload_date,
    additive_source = any_of(chars_cols$add$source),
    replacement_source = any_of(chars_cols$replace$source)
  ) %>%
  mutate(
    ind_pin_is_multicard = FALSE,
    year = as.character(year)
  )

# Merge the HIE data with the training data, updating/adding to training data
# characteristics
training_data_w_hie <- training_data %>%
  mutate(across(
    all_of(ccao::chars_cols$add$target),
    ~ recode_column_type(.x, cur_column())
  )) %>%
  left_join(
    hie_data_training_sparse,
    by = c("meta_pin" = "pin", "year", "ind_pin_is_multicard")
  ) %>%
  mutate(qu_class = ifelse(qu_class != "288", qu_class, meta_class)) %>%
  ccao::chars_update(
    additive_target = any_of(chars_cols$add$target),
    replacement_target = any_of(chars_cols$replace$target)
  ) %>%
  select(-starts_with("qu_")) %>%
  mutate(
    hie_num_active = replace_na(hie_num_active, 0),
    char_porch = recode(char_porch, "3" = "0")
  ) %>%
  relocate(hie_num_active, .before = meta_cdu)


#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
# 5. Add Features and Clean ----------------------------------------------------
#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
message("Adding time features and cleaning")

## 5.1. Training Data ----------------------------------------------------------

# Clean up the training data. Goal is to get it into a publishable format.
# Final featurization, missingness, etc. is handled via Tidymodels recipes
training_data_clean <- training_data_w_hie %>%
  # Recode factor variables using the definitions stored in ccao::vars_dict
  # This will remove any categories not stored in the dictionary and convert
  # them to NA (useful since there are a lot of misrecorded variables)
  ccao::vars_recode(cols = starts_with("char_"), code_type = "code") %>%
  # Recode the number of apartments from its numeric code to its actual number
  # of units. Additionally, ensure non-multi-family PINs always have NONE apts
  ccao::vars_recode(
    cols = all_of("char_apts"),
    code_type = "short",
    as_factor = FALSE
  ) %>%
  mutate(
    char_apts = case_when(
      char_class %in% c("211", "212") & !is.na(char_apts) ~ char_apts,
      char_class %in% c("211", "212") & is.na(char_apts) ~ "UNKNOWN",
      TRUE ~ "NONE"
    ),
    char_apts = factor(
      char_apts,
      levels = c("TWO", "THREE", "FOUR", "FIVE", "SIX", "UNKNOWN", "NONE")
    ),
    char_ncu = ifelse(char_class == "212" & !is.na(char_ncu), char_ncu, 0)
  ) %>%
  mutate(
    across(starts_with("loc_tax_"), process_array_column),
    loc_tax_municipality_name =
      replace_na(loc_tax_municipality_name, "UNINCORPORATED")
  ) %>%
  # Coerce columns to the data types recorded in the dictionary. Necessary
  # because the SQL drivers will often coerce types on pull (boolean becomes
  # character)
  mutate(across(
    any_of(col_type_dict$var_name),
    ~ recode_column_type(.x, cur_column())
  )) %>%
  mutate(
    # Miscellaneous column-level cleanup
    ccao_is_corner_lot = replace_na(ccao_is_corner_lot, FALSE),
    across(where(is.character), \(x) na_if(x, "")),
    across(where(bit64::is.integer64), \(x) as.numeric(x))
  ) %>%
  # Get a count of the number of sales that have occurred in the last n years
  left_join(
    left_join(
      training_data %>%
        select(meta_pin, meta_sale_document_num, meta_sale_date),
      training_data %>%
        filter(!sv_is_outlier) %>%
        select(meta_pin, meta_sale_date),
      by = "meta_pin",
      relationship = "many-to-many"
    ) %>%
      # as.duration(1) excludes the same sale from being identified as within
      # 3 years of itself.
      #
      # We actually _do_ want the model to know about the current sale when it
      # considers this feature in the training set, because this feature is
      # intended to help tease out otherwise-unobservable differences between
      # sold and unsold parcels, and the fact that a training observation is a
      # real-world sale is relevant info in that context. But including the
      # current sale in the count would make it harder to compare this feature
      # to the assessment set. For a detailed explanation, see the comment on
      # the corresponding feature in the assessment set
      mutate(within_n_years = between(
        meta_sale_date.x - meta_sale_date.y,
        as.duration(1),
        as.duration(years(params$input$n_years_prior))
      )) %>%
      # Distinct is necessary because of multicard sales
      distinct() %>%
      summarise(
        meta_sale_count_past_n_years = as.numeric(
          sum(within_n_years, na.rm = TRUE)
        ),
        .by = c("meta_pin", "meta_sale_document_num")
      ),
    by = c("meta_pin", "meta_sale_document_num")
  ) %>%
  # Get the number of years between each sale and the PIN's previous sale, and
  # whether that previous sale was a quick resale
  add_last_sale_features(sale_history, as_of = meta_sale_date) %>%
  # Create time/date features using lubridate
  mutate(
    # Calculate interval periods and time since the start of the sales sample
    time_interval = interval(
      make_date(params$input$min_sale_year, 1, 1),
      ymd(meta_sale_date)
    ),
    time_sale_year = as.numeric(year(meta_sale_date)),
    time_sale_day = as.numeric(time_interval %/% days(1)) + 1,
    # Get components of dates to correct for seasonality and other factors
    time_sale_quarter_of_year = paste0("Q", quarter(meta_sale_date)),
    time_sale_month_of_year = as.integer(month(meta_sale_date)),
    time_sale_day_of_year = as.integer(yday(meta_sale_date)),
    time_sale_day_of_month = as.integer(day(meta_sale_date)),
    time_sale_day_of_week = as.integer(wday(meta_sale_date)),
    time_sale_post_covid = meta_sale_date >= make_date(2020, 3, 15)
  ) %>%
  # Reorder resulting columns
  select(-any_of(c("time_interval"))) %>%
  relocate(starts_with("sv_"), .after = everything()) %>%
  relocate("year", .after = everything()) %>%
  relocate(
    c(
      "meta_sale_count_past_n_years",
      "meta_sale_years_since_last_sale",
      "meta_sale_last_sale_was_quick_resale"
    ),
    .after = meta_sale_buyer_name
  ) %>%
  # Drop invalid sales outside the sample date range or with obvious incorrect
  # characteristic values
  filter(
    between(
      meta_sale_date,
      make_date(params$input$min_sale_year, 1, 1),
      make_date(params$input$max_sale_year, 12, 31)
    ),
    between(char_bldg_sf, 0, 60000),
    between(char_beds, 0, 40),
    between(char_rooms, 0, 50),
    between(char_fbath, 0, 15),
    between(char_hbath, 0, 10),
  ) %>%
  mutate(
    # Recode unexpectedly low values to NA
    char_bldg_sf = replace(char_bldg_sf, which(char_bldg_sf < 300), NA),
    char_land_sf = replace(char_land_sf, which(char_land_sf < 300), NA),
    across(
      c(char_beds, char_rooms, char_fbath),
      \(x) replace(x, which(x == 0), NA)
    )
  ) %>%
  as_tibble() %>%
  write_parquet(paths$input$training$local)

# Reproducible via the model seed and the subset fraction params tracked by DVC
if (params$input$subset$enable) {
  set.seed(params$model$seed)

  message(
    "Creating stratified training data subset ",
    "(fraction: ", params$input$subset$fraction, ")"
  )

  training_data_clean %>%
    group_by(time_sale_year, meta_township_code, meta_class) %>%
    group_modify(~ {
      n_sample <- max(1L, ceiling(nrow(.x) * params$input$subset$fraction))
      slice_sample(.x, n = n_sample)
    }) %>%
    ungroup() %>%
    write_parquet(paths$input$training$local)
}

## 5.2. Assessment Data --------------------------------------------------------

# Clean the assessment data. This is the target data that the trained model is
# used on. The cleaning steps are the same as above, with the exception of the
# time variables and identifying complexes
assessment_data_clean <- assessment_data %>%
  ccao::vars_recode(cols = starts_with("char_"), code_type = "code") %>%
  ccao::vars_recode(
    cols = all_of("char_apts"),
    code_type = "short",
    as_factor = FALSE
  ) %>%
  # Apply the helper function to process array columns
  mutate(
    across(starts_with("loc_tax_"), process_array_column),
    loc_tax_municipality_name =
      replace_na(loc_tax_municipality_name, "UNINCORPORATED")
  ) %>%
  mutate(
    char_apts = case_when(
      char_class %in% c("211", "212") & !is.na(char_apts) ~ char_apts,
      char_class %in% c("211", "212") & is.na(char_apts) ~ "UNKNOWN",
      TRUE ~ "NONE"
    ),
    char_apts = factor(
      char_apts,
      levels = c("TWO", "THREE", "FOUR", "FIVE", "SIX", "UNKNOWN", "NONE")
    ),
    char_ncu = ifelse(char_class == "212" & !is.na(char_ncu), char_ncu, 0)
  ) %>%
  mutate(across(
    any_of(col_type_dict$var_name),
    ~ recode_column_type(.x, cur_column())
  )) %>%
  # Same feature cleanup as the training data
  mutate(
    ccao_is_corner_lot = replace_na(ccao_is_corner_lot, FALSE),
    across(where(is.character), \(x) na_if(x, "")),
    across(where(bit64::is.integer64), \(x) as.numeric(x))
  ) %>%
  # Get a count of the number of sales that have occurred in the last n years
  left_join(
    left_join(
      assessment_data %>% select(meta_pin),
      training_data %>%
        filter(!sv_is_outlier) %>%
        select(meta_pin, meta_sale_date),
      by = "meta_pin",
      relationship = "many-to-many"
    ) %>%
      # as.duration(1) excludes the same sale from being identified as within
      # 3 years of itself
      mutate(within_n_years = between(
        # Here we're looking back from the lien date instead of the sale date,
        # as in the training data
        ymd(params$assessment$date) - as_date(meta_sale_date),
        as.duration(1),
        as.duration(years(params$input$n_years_prior))
      )) %>%
      # Distinct is necessary because of multicard sales
      distinct() %>%
      summarise(
        # Subtract 1 from the count of prior sales, so that it is comparable to
        # the version of this feature implemented on the training set. The
        # reasoning behind this choice is complicated, so read on for a
        # detailed explanation.
        #
        # The goal of this feature is to help capture the likely but
        # unobservable quality differences between parcels that have recently
        # sold more than once (possible flips) and parcels that have not. We
        # construct it as a count of recent sales rather than a binary indicator
        # because we think the number of recent sales correlates with
        # unobservable quality differences.
        #
        # When we construct this feature in the training data, we want to
        # include the current sale in the count of recent sales, because it adds
        # valuable information: If, say, the parcel sold a year ago, and it is
        # selling again today, then today's sale is likely to represent a flip,
        # and we want the model to know there have been two recent sales when it
        # learns from today's sale price. When we construct the feature in the
        # assessment set, however, we _don't_ want to include the current "sale"
        # in the count because it is purely synthetic, used solely for
        # assessment and not corresponding to a real event in the world. As
        # a result, the assessment count must be one less than the training
        # count for an observation with otherwise identical sale history.
        #
        # There's a problem that complicates the idea of including the current
        # observation in the count of recent sales for the training data,
        # however: If we do that, there will be no training observations with
        # zero recent sales, which is the most common value in the assessment
        # set. In other words, the training data can never give us any info
        # about parcels that have no recent sales. So when we construct this
        # feature for the assessment set, we group together parcels with
        # no recent sales and parcels with one recent sale to reflect
        # the fact that the model can't distinguish between them.
        #
        # Given our goal of including the current sale in the training count
        # while grouping together parcels with 0 and 1 recent sale in the
        # assessment count, we can choose between two approaches:
        #
        # 1. Include the current observation in the training count, exclude it
        #    from the assessment count, and coalesce 0 to 1 in the assessment
        #    count
        #
        # 2. Exclude the current observation from both the training and
        #    assessment counts, decrement assessment counts by 1 to exclude the
        #    synthetic "sale" on the lien date, and coalesce -1 to 0 in the
        #    assessment count
        #
        # These approaches are equivalent in terms of the information they
        # provide the model; in essence, they correspond to a choice between
        # using 0 or 1 as the index for the count. We use approach 2, i.e. a
        # count index of 0, for no principled reason other than that it's the
        # way we have always done it.
        meta_sale_count_past_n_years = as.numeric(
          pmax(sum(within_n_years, na.rm = TRUE) - 1, 0)
        ),
        .by = "meta_pin"
      ),
    by = "meta_pin",
    relationship = "many-to-many"
  ) %>%
  # Get the number of years since each PIN's last sale and whether that sale
  # was a quick resale. Here we look back from the lien date. The quick resale
  # indicator always describes the PIN's most recent sale. The years since last
  # sale need more care for PINs that sold in the n years before the lien date,
  # because a small value means something different in the training data: there
  # it marks a PIN that sold again soon after it was bought, which is often a
  # home that was fixed up to resell, while most recently bought PINs in the
  # assessment data are simply still held by the buyer. So:
  #
  # 1. A PIN bought more than the phase-in period before the lien date (but
  #    still within the n years) is treated as if it sold n years ago, the
  #    most recent value for which the sale count above is zero in the
  #    training data
  #
  # 2. A PIN bought within the phase-in period starts at the value that its
  #    purchase has in the training data (the years between the purchase and
  #    the sale before it) and moves in a straight line to n years as the
  #    time since the purchase approaches the end of the phase-in period. This
  #    avoids a jump in the value on the day of the purchase or at any point
  #    after it
  left_join(
    sale_history %>%
      filter(
        last_sale_date >
          ymd(params$assessment$date) - years(params$input$n_years_prior)
      ) %>%
      slice_max(last_sale_date, by = "meta_pin") %>%
      select(
        meta_pin,
        recent_sale_date = last_sale_date,
        recent_sale_quick_resale = last_sale_quick_resale
      ),
    by = "meta_pin"
  ) %>%
  mutate(
    years_since_recent_sale = as.numeric(
      ymd(params$assessment$date) - recent_sale_date
    ) / 365.25,
    # Share of the phase-in period that has passed since the recent sale. It
    # is missing for PINs with no recent sale and 1 or more for PINs that were
    # bought before the phase-in period
    phase_in_share = years_since_recent_sale /
      params$input$years_since_last_sale$phase_in_years,
    is_in_phase_in = !is.na(phase_in_share) & phase_in_share < 1
  ) %>%
  # For PINs in the phase-in period, look back from the purchase to get the
  # value that the purchase has in the training data
  add_last_sale_features(
    sale_history,
    as_of = if_else(
      is_in_phase_in, recent_sale_date, ymd(params$assessment$date)
    )
  ) %>%
  mutate(
    meta_sale_years_since_last_sale = case_when(
      is_in_phase_in ~ meta_sale_years_since_last_sale + phase_in_share *
        (params$input$n_years_prior - meta_sale_years_since_last_sale),
      !is.na(recent_sale_date) ~ params$input$n_years_prior,
      TRUE ~ meta_sale_years_since_last_sale
    ) %>%
      # As in the training data, the value is never more than the age of the
      # home or the maximum, and never less than the minimum
      pmin(
        as.numeric(ymd(params$assessment$date) - make_date(char_yrblt)) /
          365.25,
        params$input$years_since_last_sale$max,
        na.rm = TRUE
      ) %>%
      pmax(params$input$years_since_last_sale$min),
    # For PINs in the phase-in period, the lookup above describes the sale
    # before the purchase, so use the purchase itself instead
    meta_sale_last_sale_was_quick_resale = if_else(
      is_in_phase_in,
      as.numeric(recent_sale_quick_resale),
      meta_sale_last_sale_was_quick_resale
    )
  ) %>%
  select(-c(
    recent_sale_date, recent_sale_quick_resale, years_since_recent_sale,
    phase_in_share, is_in_phase_in
  )) %>%
  # Create sale date features BASED ON THE ASSESSMENT DATE. The model predicts
  # the sale price of properties on the date of assessment. Not the date of an
  # actual sale
  dplyr::mutate(
    meta_sale_date = as_date(params$assessment$date),
    time_interval = interval(
      make_date(params$input$min_sale_year, 1, 1),
      ymd(meta_sale_date)
    ),
    time_sale_year = as.numeric(year(meta_sale_date)),
    time_sale_day = as.numeric(time_interval %/% days(1)) + 1,
    time_sale_quarter_of_year = paste0("Q", quarter(meta_sale_date)),
    time_sale_month_of_year = as.integer(month(meta_sale_date)),
    time_sale_day_of_year = as.integer(yday(meta_sale_date)),
    time_sale_day_of_month = as.integer(day(meta_sale_date)),
    time_sale_day_of_week = as.integer(wday(meta_sale_date)),
    time_sale_post_covid = meta_sale_date >= make_date(2020, 3, 15)
  ) %>%
  select(-any_of(c("time_interval"))) %>%
  relocate(starts_with("sv_"), .after = everything()) %>%
  relocate("year", .after = everything()) %>%
  relocate(starts_with("meta_sale_"), .before = meta_cdu) %>%
  as_tibble() %>%
  write_parquet(paths$input$assessment$local)


## 5.3. Complex IDs ------------------------------------------------------------
message("Creating townhome complex identifiers")

# Townhomes and rowhomes within the same "complex" or building should
# ultimately receive the same final assessed value. However, a single row of
# identical townhomes can have multiple PINs and the CCAO does not maintain a
# unique complex ID. Further, PINs within a complex often have nearly, but not
# exactly, identical characteristics.

# To solve this issue and assign each complex an ID, we do some clever "fuzzy"
# joining and then link each PIN into an undirected graph. See this SO post
# for more details on the methodology:
# https://stackoverflow.com/questions/68353869/create-group-based-on-fuzzy-criteria # nolint
complex_id_temp <- assessment_data_clean %>%
  filter(meta_class %in% c("210", "295")) %>%
  # Self-join with attributes that must be exactly matching
  select(
    meta_pin, meta_card_num, meta_township_code,
    all_of(params$input$complex$match_exact),
    any_of(paste0("char_", names(params$input$complex$match_fuzzy))),
    loc_x_3435, loc_y_3435
  ) %>%
  full_join(
    eval(.),
    by = params$input$complex$match_exact,
    multiple = "all",
    relationship = "many-to-many"
  ) %>%
  # Filter with attributes that can be "fuzzy" matched
  filter(
    char_rooms.x >= char_rooms.y - params$input$complex$match_fuzzy$rooms,
    char_rooms.x <= char_rooms.y + params$input$complex$match_fuzzy$rooms,
    char_bldg_sf.x >= char_bldg_sf.y - params$input$complex$match_fuzzy$bldg_sf,
    char_bldg_sf.x <= char_bldg_sf.y + params$input$complex$match_fuzzy$bldg_sf,
    # nolint start
    (char_yrblt.x >= char_yrblt.y - params$input$complex$match_fuzzy$yrblt &
      char_yrblt.x <= char_yrblt.y + params$input$complex$match_fuzzy$yrblt) |
      is.na(char_yrblt.x),
    # Units must be within 250 feet of other units
    (loc_x_3435.x >= loc_x_3435.y - params$input$complex$match_fuzzy$dist_ft &
      loc_x_3435.x <= loc_x_3435.y + params$input$complex$match_fuzzy$dist_ft) |
      is.na(loc_x_3435.x),
    (loc_y_3435.x >= loc_y_3435.y - params$input$complex$match_fuzzy$dist_ft &
      loc_y_3435.x <= loc_y_3435.y + params$input$complex$match_fuzzy$dist_ft) |
      is.na(loc_y_3435.x)
    # nolint end
  ) %>%
  # Combine PINs into a graph
  select(meta_pin.x, meta_pin.y) %>%
  igraph::graph_from_data_frame(directed = FALSE) %>%
  igraph::components() %>%
  igraph::membership() %>%
  # Convert graph to tibble and clean up
  utils::stack() %>%
  as_tibble() %>%
  mutate(ind = as.character(ind)) %>%
  rename(meta_pin = ind, meta_complex_id = values)

# Attach original PIN data and fill any missing complexes with
# a sequential integer
complex_id_data <- assessment_data_clean %>%
  filter(meta_class %in% c("210", "295")) %>%
  distinct(meta_pin, meta_township_code) %>%
  left_join(complex_id_temp, by = "meta_pin") %>%
  arrange(meta_complex_id) %>%
  mutate(meta_complex_id = ifelse(
    !is.na(meta_complex_id),
    meta_complex_id,
    lag(meta_complex_id) + 1
  )) %>%
  # Break long "chains" of fuzzy matched properties into separate groups if the
  # chain spans more than the allowed square foot difference
  left_join(
    assessment_data_clean %>%
      filter(meta_class %in% c("210", "295")) %>%
      group_by(meta_pin) %>%
      summarize(tot_sqft = sum(char_bldg_sf)),
    by = "meta_pin"
  ) %>%
  group_by(meta_complex_id) %>%
  mutate(
    char_break = floor(tot_sqft / params$input$complex$match_fuzzy$bldg_sf),
    char_break = char_break - min(char_break),
    char_break = floor(char_break / 2)
  ) %>%
  group_by(meta_complex_id, char_break) %>%
  mutate(meta_complex_id = cur_group_id()) %>%
  ungroup() %>%
  select(-c(tot_sqft, char_break)) %>%
  mutate(meta_complex_id = as.numeric(meta_complex_id)) %>%
  write_parquet(paths$input$complex_id$local)


## 5.4. Land Rates -------------------------------------------------------------
message("Saving land rates")

# Write land data directly to file, since it's already mostly clean
land_nbhd_rate_data %>%
  select(meta_nbhd = town_nbhd, meta_class = class, land_rate_per_sqft) %>%
  write_parquet(paths$input$land_nbhd_rate$local)

# Reminder to upload to DVC store
message(
  "Be sure to add updated input data to DVC and finalized data to S3\n",
  "See https://dvc.org/doc/start/data-management/data-versioning ",
  "for more information"
)

# End the stage timer
tictoc::toc(log = FALSE)
