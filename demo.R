# Set up connection to snowflake -----------------------------------------------
con <- DBI::dbConnect(
  odbc::snowflake(),
  warehouse = "DEFAULT_WH",
  database = "LENDING_CLUB",
  schema = "PUBLIC"
)



# Load Packages ----------------------------------------------------------------
library(tidymodels)
library(orbital)
library(dbplyr)



# Prepare data for fitting -----------------------------------------------------
lendingclub_dat <- con |>
  tbl("LOAN_DATA") |>
  mutate(
    ISSUE_YEAR = as.integer(str_sub(ISSUE_D, start = 5)),
    ISSUE_MONTH = as.integer(
      case_match(
        str_sub(ISSUE_D, end = 3),
        "Jan" ~ 1,
        "Feb" ~ 2,
        "Mar" ~ 3,
        "Apr" ~ 4,
        "May" ~ 5,
        "Jun" ~ 6,
        "Jul" ~ 7,
        "Aug" ~ 8,
        "Sep" ~ 9,
        "Oct" ~ 10,
        "Nov" ~ 11,
        "Dec" ~ 12
      )
    )
  )

lendingclub_sample <- lendingclub_dat |>
  filter(ISSUE_YEAR == 2016) |>
  slice_sample(n = 5000)

lendingclub_prep <- lendingclub_sample |>
  select(INT_RATE, TERM, BC_UTIL, BC_OPEN_TO_BUY, ALL_UTIL) |>
  mutate(INT_RATE = as.numeric(str_remove(INT_RATE, "%"))) |>
  filter(!if_any(everything(), is.na)) |>
  collect()



# Specifying a model -----------------------------------------------------------
lendingclub_rec <- recipe(INT_RATE ~ ., data = lendingclub_prep) |>
  step_mutate(TERM = (TERM == "60 months")) |>
  step_mutate(across(!TERM, as.numeric)) |>
  step_normalize(all_numeric_predictors()) |>
  step_impute_mean(all_of(c("BC_OPEN_TO_BUY", "BC_UTIL"))) |>
  step_filter(!if_any(everything(), is.na))

lendingclub_lr <- linear_reg()

lendingclub_wf <- workflow() |>
  add_model(lendingclub_lr) |>
  add_recipe(lendingclub_rec)

lendingclub_wf



# Fitting the model ------------------------------------------------------------
lendingclub_fit <- lendingclub_wf |>
  fit(data = lendingclub_prep)



# Predicting with the model locally --------------------------------------------
predict(lendingclub_fit, lendingclub_prep)



# Using orbital ----------------------------------------------------------------
orbital_obj <- orbital(lendingclub_fit)
orbital_obj



# Generating SQL ---------------------------------------------------------------
sql_predictor <- orbital_sql(orbital_obj, con)
sql_predictor



# Running predictions directly in the database ---------------------------------
preds <- predict(orbital_obj, lendingclub_dat) |>
  compute(name = "LENDING_CLUB_PREDICTIONS_TEMP")

preds |> filter(!is.na(.pred))

preds |> count()



