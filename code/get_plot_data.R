library(polycor)
library(survey)
#devtools::install_github("ebenmichael/multical")
library(multical)
library(MatchIt)
library(xtable)

########################################
#### FUNCTIONS
########################################


#' Calculate the windowpane response rate
#' 
#' For a given variable, calculates the proportion of
#' responses taking on windowpane values by country
#' 
#' @param df A data.frame
#' @param varname Name of variable as string
#' @param floor_0 TRUE if var is 0-10, FALSE if 1-10
#' @param weighted Whether to use survey weights
#' 
#' @returns A data.frame 
get_window_by_country <- function(df, varname, floor_0, weighted) {
  
  if (floor_0 == TRUE & weighted == TRUE) {
    
    df <- df |>
      mutate(in_window = case_when(
        !!sym(varname) == 0 | !!sym(varname) == 5 | !!sym(varname) == 10 ~ 1,
        is.na(!!sym(varname)) ~ NaN,
        .default = 0)) |>
      group_by(country) |>
      summarize(prop_window = weighted.mean(in_window, w = survey_weight, na.rm = TRUE)) |>
      as.data.frame()
    
    df$weighted <- 1
    
  }
  
  if (floor_0 == TRUE & weighted == FALSE) {
    
    df <- df |>
      mutate(in_window = case_when(
        !!sym(varname) == 0 | !!sym(varname) == 5 | !!sym(varname) == 10 ~ 1,
        is.na(!!sym(varname)) ~ NaN,
        .default = 0)) |>
      group_by(country) |>
      summarize(prop_window = mean(in_window, na.rm = TRUE)) |>
      as.data.frame()
    
    df$weighted <- 0
    
  }
  
  if (floor_0 == FALSE & weighted == TRUE) {
    
    df <- df |>
      mutate(in_window = case_when(
        !!sym(varname) == 1 | !!sym(varname) == 5 | !!sym(varname) == 10 ~ 1,
        is.na(!!sym(varname)) ~ NaN,
        .default = 0)) |>
      group_by(country) |>
      summarize(prop_window = weighted.mean(in_window, w = survey_weight, na.rm = TRUE)) |>
      as.data.frame()
    
    df$weighted <- 1
    
  }
  
  if (floor_0 == FALSE & weighted == FALSE) {
    
    df <- df |>
      mutate(in_window = case_when(
        !!sym(varname) == 1 | !!sym(varname) == 5 | !!sym(varname) == 10 ~ 1,
        is.na(!!sym(varname)) ~ NaN,
        .default = 0)) |>
      group_by(country) |>
      summarize(prop_window = mean(in_window, na.rm = TRUE)) |>
      as.data.frame()
    
    df$weighted <- 0
    
  }
  
  df$varname <- varname
  
  return(df)
  
}

#' @param df data.frame
#' @param varname name of variable as string
#' @param weighted whether to use survey weights
#' for a given variable, returns a data.frame with the proportion 
#' of responses taking on the highest value for each country
get_ceiling_by_country <- function(df, varname, weighted) {
  
  if (weighted == TRUE) {
    
    df <- df |>
      mutate(in_window = case_when(
        !!sym(varname) == 10 ~ 1,
        is.na(!!sym(varname)) ~ NaN,
        .default = 0)) |>
      group_by(country) |>
      summarize(prop_ceiling = weighted.mean(in_window, w = survey_weight, na.rm = TRUE)) |>
      as.data.frame()
    
    df$weighted <- 1
    
  }
  
  if (weighted == FALSE) {
    
    df <- df |>
      mutate(in_window = case_when(
        !!sym(varname) == 10 ~ 1,
        is.na(!!sym(varname)) ~ NaN,
        .default = 0)) |>
      group_by(country) |>
      summarize(prop_ceiling = mean(in_window, na.rm = TRUE)) |>
      as.data.frame()
    
    df$weighted <- 0
    
  }
  
  df$varname <- varname
  
  return(df)
  
}

#' @param df data.frame
#' @param varname name of variable as string
#' for a given variable, returns a data.frame with the proportion 
#' of responses taking on WP vals for each country--mode pair
get_window_mode_gfs <- function(df, varname, weight_name) {
  
    df <- df |>
      mutate(in_window = case_when(
        !!sym(varname) == 0 | !!sym(varname) == 5 | !!sym(varname) == 10 ~ 1,
        is.na(!!sym(varname)) ~ NaN,
        .default = 0)) |>
      group_by(country, survey_mode) |>
      summarize(prop_window = mean(in_window, na.rm = TRUE),
                prop_window_wtd = weighted.mean(in_window, w = !!sym(weight_name), na.rm = TRUE)) |>
      as.data.frame() |>
      mutate(weight_name = weight_name)

  return(df)
  
}

#' Creates target "population" proportions for a sample,
#' which will then be re-weighted to match those target proportions.
#' 
#' Taken from https://codeocean.com/capsule/8221312/tree/v1 from
#' Caughey et al.'s Cambridge Elements volume on survey weighting.
#'
#' @param target_design svydesign object for target population or sample.
#' @param target_formula A formula to use to compute cell proportions.
#' 
#' @returns A vector of target proportions.
create_targets <- function (target_design, target_formula) {
  
  target_mf <- model.frame(target_formula, model.frame(target_design))
  target_mm <- model.matrix(target_formula, target_mf)
  wts <- weights(target_design)
  colSums(target_mm * wts) / sum(wts)
  
}


#' Creates linear raking and generalized / entropy raking weights
#' for a given country's telephone responses.
#' 
#' Borrows heavily from https://codeocean.com/capsule/8221312/tree/v1 from
#' Caughey et al.'s Cambridge Elements volume on survey weighting.
#' 
#' @param country_name A string
#' @param verbose TRUE to observe progress. Useful for identifying countries that take a long time or cause errors.
#' 
#' @returns A full data.frame with weights added as covariates. gfs is hardcoded as starting data.frame.
get_country_weights <- function(country_name, verbose = FALSE) {
  
  if (verbose == TRUE) {
    
    print(country_name)
    
  }
  
  one_country_df <- gfs |>
    filter(country == country_name,
           common_support == 1)
  
  ## Split the data
  dat_web <- subset(one_country_df, survey_mode == "CAWI")  # target group
  dat_phone <- subset(one_country_df, survey_mode == "CATI")  # group to reweight
  
  web_design <- svydesign(ids = ~1, data = dat_web)
  phone_design <- svydesign(ids = ~1, data = dat_phone)
  
  ## Formula notation for auxiliary vector (function of auxiliary variables)
  
  if (country_name == "EGY" | country_name == "IND" | country_name == "KEN" | 
      country_name == "NGA" | country_name == "ZAF" | country_name == "TZA") {
    
    target_formula <- ~ age_group + educ + emp + inc_q + marital_status + urban
    
  } else {
  
    target_formula <- ~ age_group + educ + emp + inc_q + marital_status + urban + recruit_mode
  
  }
  
  ## Vector of targets
  targets <- create_targets(web_design, target_formula)
  
  ## linear raking
  linear_weights <- calibrate(design = phone_design,
                              formula = target_formula,
                              population = targets,
                              calfun = "linear",
                              bounds = c(0, Inf))
  
  linear_weights <- weights(linear_weights)
  dat_phone$linear_weights <- linear_weights
  linear_threshold <- median(linear_weights) + 6*IQR(linear_weights)
  dat_phone$trimmed_lin_weights <- pmin(linear_weights, linear_threshold)
  
  if (verbose == TRUE) {
    
    print("linear done")
    
  }
  
  ## generalized raking
  rake_weights <- calibrate(design = phone_design,
                            formula = target_formula,
                            population = targets,
                            calfun = "raking")
  
  rake_weights <- weights(rake_weights)
  dat_phone$rake_weights <- rake_weights
  rake_threshold <- median(rake_weights) + 6*IQR(rake_weights)
  dat_phone$trimmed_rake_weights <- pmin(rake_weights, rake_threshold)
  
  if (verbose == TRUE) {
    
    print("rake done")
    
  }  
  
  dat_web[, c("linear_weights", "rake_weights", 
              "trimmed_lin_weights", "trimmed_rake_weights")] <- 1
  
  country_df <- bind_rows(dat_web, dat_phone)
  
  return(country_df)
  
}


#' Creates multilevel calibration weights for a given country's 
#' responses. See the Ben-Michael et al. article in Political Analysis.
#' 
#' Due to problems with getting the code to run when the target samp is smaller
#' than the non-target samp, the target was set to be the larger sub-sample in each
#' country, meaning sometimes the web sample was re-weighted to look like the phone
#' sample, and other times the phone sample was re-weighted to look like the web sample.
#' 
#' Borrows heavily from https://codeocean.com/capsule/8221312/tree/v1 from
#' Caughey et al.'s Cambridge Elements volume on survey weighting.
#' 
#' @param country_name A string
#' @param verbose TRUE to observe progress. Useful for identifying countries that take a long time or cause errors.
#' 
#' @returns A full data.frame with weights added as covariates. gfs is hardcoded as starting data.frame.
get_country_weights_mc <- function(country_name, verbose = FALSE) {
  
  if (verbose == TRUE) {
    
    print(country_name)
    
  }
  
  target_phone <- unname(unlist(mode_counts[mode_counts$country == country_name, "target_phone"]))
  
  one_country_df <- gfs |>
    filter(country == country_name,
           common_support == 1)
  
  if (target_phone == 1) {
    
    ## Split the data
    dat_target <- subset(one_country_df, survey_mode == "CATI")  # target group
    dat_samp <- subset(one_country_df, survey_mode == "CAWI")  # group to reweight
    
  } else {
    
    ## Split the data
    dat_target <- subset(one_country_df, survey_mode == "CAWI")  # target group
    dat_samp <- subset(one_country_df, survey_mode == "CATI")  # group to reweight
    
  }
  
  ## multi-level calibration weights
  
  if (country_name == "EGY" | country_name == "IND" | country_name == "KEN" | 
      country_name == "NGA" | country_name == "ZAF" | country_name == "TZA") {
    
    multical_weights <- multical(~ age_group + educ + emp + inc_q + marital_status + urban,
                                 dat_samp, dat_target, order = 2)
    
    
  } else {
    
    multical_weights <- multical(~ age_group + educ + emp + inc_q + marital_status + urban + recruit_mode,
                                 dat_samp, dat_target, order = 2)
    
  }

  multical_weights <- weights(multical_weights)
  dat_samp$multical_weights <- multical_weights
  multical_threshold <- median(multical_weights) + 6*IQR(multical_weights)
  dat_samp$trimmed_mult_weights <- pmin(multical_weights, multical_threshold)
  
  if (verbose == TRUE) {
    
    print("multical done")
    
  }  
  
  dat_target[, c("multical_weights", "trimmed_mult_weights")] <- 1
  
  country_df <- bind_rows(dat_target, dat_samp)
  
  return(country_df)
  
}



#' @param country_name country name as string
#' creates indicator for whether observation is in
#' a region of common support
get_common_support_var <- function(country_name) {
  
  one_country_df <- gfs |>
    filter(country == country_name) 
  
  m <- matchit(
    survey_mode ~ age_group + educ + emp + inc_q + marital_status +
      urban + recruit_mode,
    data = one_country_df,
    method = "exact"
  )
  
  one_country_df$common_support <- as.numeric(m$weights > 0)
  
  return(one_country_df)
  
}

#' @param target_pop which sub-sample was treated as the "target" pop
#' @param weight_val type of weight
#' returns xtable object giving weighted prop of WP responses by svy mode 
get_wp_tab <- function(df = reweighted_wp_props, target_pop = "CAWI", weight_val = "rake_weights") {
  
  if (target_pop == "CAWI") {
    
    df |>
      filter(weight_name == weight_val) |>
      dplyr::select(-c(prop_window_wtd_CAWI, weight_name)) |>
      mutate(across(where(is.numeric), ~ round(.x * 100, 1))) |>
      dplyr::select(country, prop_window_CAWI, prop_window_CATI, prop_window_wtd_CATI) |>
      arrange(desc(prop_window_CAWI)) |>
      xtable(caption = weight_val,
             label = paste0("tab:", make.names(weight_val)),
             digits = 1) 
    
  } else {
    
    df |>
      filter(weight_name == weight_val) |>
      dplyr::select(-c(prop_window_wtd_CAWI, weight_name)) |>
      mutate(across(where(is.numeric), ~ round(.x * 100, 1))) |>
      dplyr::select(country, prop_window_CAWI, prop_window_CATI, prop_window_wtd_CATI) |>
      arrange(desc(prop_window_CAWI)) |>
      xtable(caption = weight_val,
             label = paste0("tab:", make.names(weight_val)),
             digits = 1) 
    
  }
  
}

##########################################
#### CALCULATING WP RESPONSE PROPORTIONS
##########################################




#########
## WVS
#########

wvs <- readRDS(here("data", "wvs_clean.rds")) |>
  select(free_choice, life_sat, finance_sat, country,
         survey_mode, survey_weight) 

var_list <- rep(colnames(wvs)[!colnames(wvs) %in% c("country", "survey_mode", "survey_weight")], 2)
wgt_list <- c(rep(TRUE, length(var_list)/2), rep(FALSE, length(var_list)/2))

prop_df <- map2(.x = var_list,
                .y = wgt_list,
                .f = ~(get_window_by_country(df = wvs,
                                             varname = .x,
                                             floor_0 = FALSE,
                                             weighted = .y))) |>
  bind_rows() 

## weighted props

avg_prop_df <- prop_df |>
  filter(weighted == 1) |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_window, na.rm = TRUE))

## prop in the windowpane by item by country
saveRDS(prop_df, here("results", "full_prop_wvs.rds"))

## avg prop in the windowpane across items, by country
saveRDS(avg_prop_df, here("results", "avg_prop_wvs.rds"))

## prop 10

var_list <- rep(colnames(wvs)[!colnames(wvs) %in% c("country", "survey_mode", "survey_weight")], 2)
wgt_list <- c(rep(TRUE, length(var_list)/2), rep(FALSE, length(var_list)/2))

prop_df <- map2(.x = var_list,
                .y = wgt_list,
                .f = ~(get_ceiling_by_country(df = wvs,
                                              varname = .x,
                                              weighted = .y))) |>
  bind_rows() 

## weighted props

avg_prop_df <- prop_df |>
  filter(weighted == 1) |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_ceiling, na.rm = TRUE))

## prop by item by country
saveRDS(prop_df, here("results", "full_prop10_wvs.rds"))

## avg prop across items by country
saveRDS(avg_prop_df, here("results", "avg_prop10_wvs.rds"))


#########
## GFS
#########


gfs <- readRDS(here("data", "gfs_clean.rds")) |>
  select(BELONGING, CONTENT, EXPECT_GOOD, EXPENSES, FREEDOM,
         GIVE_UP, GRATEFUL, HAPPY, HOPE_FUTURE, LIFE_PURPOSE, 
         LIFE_SAT, LONELY, MENTAL_HEALTH, PEOPLE_HELP, PHYSICAL_HLTH,
         PROMOTE_GOOD, SAT_RELATNSHP, SHOW_LOVE, WB_FIVEYRS, WB_TODAY,
         WORRY_SAFETY, WORTHWHILE, country,
         survey_mode, survey_weight) 

var_list <- rep(colnames(gfs)[!colnames(gfs) %in% c("country", "survey_mode", "survey_weight")], 2)
wgt_list <- c(rep(TRUE, length(var_list)/2), rep(FALSE, length(var_list)/2))

prop_df <- map2(.x = var_list,
                .y = wgt_list,
                .f = ~(get_window_by_country(df = gfs,
                                             varname = .x,
                                             floor_0 = TRUE,
                                             weighted = .y))) |>
  bind_rows() 

## weighted props

avg_prop_df <- prop_df |>
  filter(weighted == 1) |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_window, na.rm = TRUE))

## prop by item by country
saveRDS(prop_df, here("results", "full_prop_gfs.rds"))

## avg prop across items by country
saveRDS(avg_prop_df, here("results", "avg_prop_gfs.rds"))

## prop 10

var_list <- rep(colnames(gfs)[!colnames(gfs) %in% c("country", "survey_mode", "survey_weight")], 2)
wgt_list <- c(rep(TRUE, length(var_list)/2), rep(FALSE, length(var_list)/2))

prop_df <- map2(.x = var_list,
                .y = wgt_list,
                .f = ~(get_ceiling_by_country(df = gfs,
                                              varname = .x,
                                              weighted = .y))) |>
  bind_rows() 

## weighted props

avg_prop_df <- prop_df |>
  filter(weighted == 1) |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_ceiling, na.rm = TRUE))

## prop by item by country
saveRDS(prop_df, here("results", "full_prop10_gfs.rds"))

## avg prop across items by country
saveRDS(avg_prop_df, here("results", "avg_prop10_gfs.rds"))


#########
## GWP
#########


gwp <- readRDS(here("data", "gwp_clean.rds")) |>
  na.omit()

var_list <- rep(colnames(gwp)[!colnames(gwp) %in% c("country", "survey_mode", "survey_weight")], 2)
wgt_list <- c(rep(TRUE, length(var_list)/2), rep(FALSE, length(var_list)/2))

prop_df <- map2(.x = var_list,
                .y = wgt_list,
                .f = ~(get_window_by_country(df = gwp,
                                             varname = .x,
                                             floor_0 = TRUE,
                                             weighted = .y))) |>
  bind_rows() 

## weighted props

avg_prop_df <- prop_df |>
  filter(weighted == 1) |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_window, na.rm = TRUE))

## prop by item by country
saveRDS(prop_df, here("results", "full_prop_gwp.rds"))

## avg prop across items by country
saveRDS(avg_prop_df, here("results", "avg_prop_gwp.rds"))

## prop10

var_list <- rep(colnames(gwp)[!colnames(gwp) %in% c("country", "survey_mode", "survey_weight")], 2)
wgt_list <- c(rep(TRUE, length(var_list)/2), rep(FALSE, length(var_list)/2))

prop_df <- map2(.x = var_list,
                .y = wgt_list,
                .f = ~(get_ceiling_by_country(df = gwp,
                                              varname = .x,
                                              weighted = .y))) |>
  bind_rows() 

## weighted props

avg_prop_df <- prop_df |>
  filter(weighted == 1) |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_ceiling, na.rm = TRUE))

## prop by item by country
saveRDS(prop_df, here("results", "full_prop10_gwp.rds"))

## prop across items by country
saveRDS(avg_prop_df, here("results", "avg_prop10_gwp.rds"))




#############################################
#### CALCULATING WP RESPONDENT PROPORTIONS
#############################################




########
## WVS
########


wvs <- readRDS(here("data", "wvs_clean.rds")) |>
  select(free_choice, life_sat, finance_sat, country,
         survey_mode, survey_weight) |>
  na.omit() |>
  mutate(window_pane_1 = if_all(free_choice:finance_sat, ~ .x %in% c(1, 5, 10))) |>
  rowwise() |>
  mutate(window_pane_2 = window_pane_1 & (n_distinct(c_across(free_choice:finance_sat))) > 1)

prop_wp_df <- wvs |>
  group_by(country) |>
  summarize(prop_wp = mean(window_pane_1),
            prop_wp_wt = weighted.mean(window_pane_1, w = survey_weight)) |>
  arrange(prop_wp)

prop_wp_df_2 <- wvs |>
  group_by(country) |>
  summarize(prop_wp = mean(window_pane_2),
            prop_wp_wt = weighted.mean(window_pane_2, w = survey_weight)) |>
  arrange(prop_wp)

prop_mode_df <- wvs |>
  group_by(country, survey_mode) |>
  summarize(prop_wp = mean(window_pane_1),
            prop_wp_wt = weighted.mean(window_pane_1, w = survey_weight)) |>
  arrange(prop_wp)

prop_mode_df_2 <- wvs |>
  group_by(country, survey_mode) |>
  summarize(prop_wp = mean(window_pane_2),
            prop_wp_wt = weighted.mean(window_pane_2, w = survey_weight)) |>
  arrange(prop_wp)

saveRDS(prop_wp_df, here("results", "respondent_wvs.rds"))
saveRDS(prop_wp_df_2, here("results", "respondent_wvs_2.rds"))
saveRDS(prop_mode_df, here("results", "resp_mode_wvs.rds"))
saveRDS(prop_mode_df_2, here("results", "resp_mode_wvs_2.rds"))

rm(wvs)



########
## GFS
########



gfs <- readRDS(here("data", "gfs_clean.rds")) |>
  select(BELONGING, CONTENT, EXPECT_GOOD, EXPENSES, FREEDOM,
         GIVE_UP, GRATEFUL, HAPPY, HOPE_FUTURE, LIFE_PURPOSE, 
         LIFE_SAT, LONELY, MENTAL_HEALTH, PEOPLE_HELP, PHYSICAL_HLTH,
         PROMOTE_GOOD, SAT_RELATNSHP, SHOW_LOVE, WB_FIVEYRS, WB_TODAY,
         WORRY_SAFETY, WORTHWHILE, country,
         survey_mode, survey_weight) |>
  na.omit() |>
  mutate(window_pane_1 = if_all(BELONGING:WORTHWHILE, ~ .x %in% c(0, 5, 10))) |>
  rowwise() |>
  mutate(window_pane_2 = window_pane_1 & (n_distinct(c_across(BELONGING:WORTHWHILE))) > 1)

prop_wp_df <- gfs |>
  group_by(country) |>
  summarize(prop_wp = mean(window_pane_1),
            prop_wp_wt = weighted.mean(window_pane_1, w = survey_weight)) |>
  arrange(prop_wp)

prop_wp_df_2 <- gfs |>
  group_by(country) |>
  summarize(prop_wp = mean(window_pane_2),
            prop_wp_wt = weighted.mean(window_pane_2, w = survey_weight)) |>
  arrange(prop_wp)

prop_mode_df <- gfs |>
  group_by(country, survey_mode) |>
  summarize(prop_wp = mean(window_pane_1),
            prop_wp_wt = weighted.mean(window_pane_1, w = survey_weight)) |>
  arrange(prop_wp)

prop_mode_df_2 <- gfs |>
  group_by(country, survey_mode) |>
  summarize(prop_wp = mean(window_pane_2),
            prop_wp_wt = weighted.mean(window_pane_2, w = survey_weight)) |>
  arrange(prop_wp)

saveRDS(prop_wp_df, here("results", "respondent_gfs.rds"))
saveRDS(prop_wp_df_2, here("results", "respondent_gfs_2.rds"))
saveRDS(prop_mode_df, here("results", "resp_mode_gfs.rds"))
saveRDS(prop_mode_df_2, here("results", "resp_mode_gfs_2.rds"))

rm(gfs)


########
## GWP
########


gwp <- readRDS(here("data", "gwp_clean.rds")) |>
  na.omit() |>
  mutate(window_pane_1 = if_all(cantril_today:cantril_future, ~ .x %in% c(1, 5, 10))) |>
  rowwise() |>
  mutate(window_pane_2 = window_pane_1 & (n_distinct(c_across(cantril_today:cantril_future))) > 1)

prop_wp_df <- gwp |>
  group_by(country) |>
  summarize(prop_wp = mean(window_pane_1),
            prop_wp_wt = weighted.mean(window_pane_1, w = survey_weight)) |>
  arrange(prop_wp)

prop_wp_df_2 <- gwp |>
  group_by(country) |>
  summarize(prop_wp = mean(window_pane_2),
            prop_wp_wt = weighted.mean(window_pane_2, w = survey_weight)) |>
  arrange(prop_wp)

prop_mode_df <- gwp |>
  group_by(country, survey_mode) |>
  summarize(prop_wp = mean(window_pane_1),
            prop_wp_wt = weighted.mean(window_pane_1, w = survey_weight)) |>
  arrange(prop_wp)

prop_mode_df_2 <- gwp |>
  group_by(country, survey_mode) |>
  summarize(prop_wp = mean(window_pane_2),
            prop_wp_wt = weighted.mean(window_pane_2, w = survey_weight)) |>
  arrange(prop_wp)

saveRDS(prop_wp_df, here("results", "respondent_gwp.rds"))
saveRDS(prop_wp_df_2, here("results", "respondent_gwp_2.rds"))
saveRDS(prop_mode_df, here("results", "resp_mode_gwp.rds"))
saveRDS(prop_mode_df_2, here("results", "resp_mode_gwp_2.rds"))





##################################################
#### CREATING DFs FOR CORR x WP %age SCATTERPLOT
##################################################



wvs_prop <- readRDS(here("results", "full_prop_wvs.rds")) |>
  filter(weighted == 1, varname == "free_choice" | varname == "finance_sat") |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_window))
  
gfs_prop <- readRDS(here("results", "full_prop_gfs.rds")) |>
  filter(weighted == 1, varname == "PHYSICAL_HLTH" | varname == "HAPPY") |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_window))

gwp_prop <- readRDS(here("results", "full_prop_gwp.rds")) |>
  filter(weighted == 1, varname == "cantril_today" | varname == "cantril_future") |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_window))

library(weights)

wvs <- readRDS(here("data", "wvs_clean.rds")) |>
  select(free_choice, finance_sat, country,
         survey_mode, survey_weight) |>
  na.omit() |>
  group_by(country) |>
  summarize(weighted_cor = wtd.cor(free_choice, finance_sat, survey_weight)[1],
            weighted_beta = coef(lm(free_choice ~ finance_sat, weights = survey_weight))[2])

wvs <- left_join(wvs, wvs_prop, by = "country")

gfs <- readRDS(here("data", "gfs_clean.rds")) |>
  select(HAPPY, PHYSICAL_HLTH, country,
         survey_mode, survey_weight) |>
  na.omit() |>
  group_by(country) |>
  summarize(weighted_cor = wtd.cor(PHYSICAL_HLTH, HAPPY, survey_weight)[1],
            weighted_beta = coef(lm(HAPPY ~ PHYSICAL_HLTH, weights = survey_weight))[2])

gfs <- left_join(gfs, gfs_prop, by = "country")

gwp <- readRDS(here("data", "gwp_clean.rds")) |>
  na.omit() |>
  group_by(country) |>
  summarize(weighted_cor = wtd.cor(cantril_today, cantril_past, survey_weight)[1],
            weighted_beta = coef(lm(cantril_today ~ cantril_past, weights = survey_weight))[2])

gwp <- left_join(gwp, gwp_prop, by = "country")

saveRDS(wvs, here("results", "for_cor_plot_wvs.rds"))
saveRDS(gfs, here("results", "for_cor_plot_gfs.rds"))
saveRDS(gwp, here("results", "for_cor_plot_gwp.rds"))



##################################################
#### CREATING DFs FOR CORR x MAX %age SCATTERPLOT
##################################################



wvs_prop <- readRDS(here("results", "full_prop10_wvs.rds")) |>
  filter(weighted == 1, varname == "free_choice" | varname == "finance_sat") |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_ceiling))

gfs_prop <- readRDS(here("results", "full_prop10_gfs.rds")) |>
  filter(weighted == 1, varname == "PHYSICAL_HLTH" | varname == "HAPPY") |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_ceiling))

gwp_prop <- readRDS(here("results", "full_prop10_gwp.rds")) |>
  filter(weighted == 1, varname == "cantril_today" | varname == "cantril_future") |>
  group_by(country) |>
  summarize(avg_prop = mean(prop_ceiling))

wvs <- readRDS(here("data", "wvs_clean.rds")) |>
  select(free_choice, life_sat, finance_sat, country,
         survey_mode, survey_weight) |>
  na.omit() |>
  group_by(country) |>
  summarize(weighted_cor = wtd.cor(free_choice, finance_sat, survey_weight)[1],
            weighted_beta = coef(lm(free_choice ~ finance_sat, weights = survey_weight))[2])

wvs <- left_join(wvs, wvs_prop, by = "country")

gfs <- readRDS(here("data", "gfs_clean.rds")) |>
  select(BELONGING, CONTENT, EXPECT_GOOD, EXPENSES, FREEDOM,
         GIVE_UP, GRATEFUL, HAPPY, HOPE_FUTURE, LIFE_PURPOSE, 
         LIFE_SAT, LONELY, MENTAL_HEALTH, PEOPLE_HELP, PHYSICAL_HLTH,
         PROMOTE_GOOD, SAT_RELATNSHP, SHOW_LOVE, WB_FIVEYRS, WB_TODAY,
         WORRY_SAFETY, WORTHWHILE, country,
         survey_mode, survey_weight) |>
  na.omit() |>
  group_by(country) |>
  summarize(weighted_cor = wtd.cor(PHYSICAL_HLTH, HAPPY, survey_weight)[1],
            weighted_beta = coef(lm(HAPPY ~ PHYSICAL_HLTH, weights = survey_weight))[2])

gfs <- left_join(gfs, gfs_prop, by = "country")

gwp <- readRDS(here("data", "gwp_clean.rds")) |>
  na.omit() |>
  group_by(country) |>
  summarize(weighted_cor = wtd.cor(cantril_today, cantril_past, survey_weight)[1],
            weighted_beta = coef(lm(cantril_today ~ cantril_past, weights = survey_weight))[2])

gwp <- left_join(gwp, gwp_prop, by = "country")

saveRDS(wvs, here("results", "for_cor_plot10_wvs.rds"))
saveRDS(gfs, here("results", "for_cor_plot10_gfs.rds"))
saveRDS(gwp, here("results", "for_cor_plot10_gwp.rds"))



################################################
#### CREATING DFs FOR SIDE-BY-SIDE HISTOGRAMS
################################################

gfs <- readRDS(here("data", "gfs_clean.rds")) |>
  select(LIFE_SAT, country,
         survey_mode, survey_weight) |>
  na.omit() |>
  group_by(country, survey_mode) |>
  summarize(unwtd_count = n()) |>
  filter(unwtd_count >= 100)

gfs <- gfs[(duplicated(gfs$country) | duplicated(gfs$country, fromLast = TRUE)),] |>
  select(country) |>
  unique() |>
  unlist() |>
  unname()

saveRDS(gfs, here("results", "mode_list_gfs.rds"))

wvs <- readRDS(here("data", "wvs_clean.rds")) |>
  select(life_sat, country,
         survey_mode, survey_weight) |>
  na.omit() |>
  group_by(country, survey_mode) |>
  summarize(unwtd_count = n()) |>
  filter(unwtd_count >= 100)

wvs <- wvs[(duplicated(wvs$country) | duplicated(wvs$country, fromLast = TRUE)),] |>
  select(country) |>
  unique() |>
  unlist() |>
  unname()

saveRDS(wvs, here("results", "mode_list_wvs.rds"))

gwp <- readRDS(here("data", "gwp_clean.rds")) |>
  na.omit() |>
  group_by(country, survey_mode) |>
  summarize(unwtd_count = n()) |>
  filter(unwtd_count >= 100)

gwp <- gwp[(duplicated(gwp$country) | duplicated(gwp$country, fromLast = TRUE)),] |>
  select(country) |>
  unique() |>
  unlist() |>
  unname()

saveRDS(gwp, here("results", "mode_list_gwp.rds"))


#######################
#### WP PROP BY MODE
#######################

gfs <- readRDS(here("data", "gfs_clean.rds"))

gfs_mode_trim <- c("IND", "TZA", "EGY",
                   "KEN", "IDN", "PHL",
                   "NGA", "TUR", "ZAF",
                   "MEX", "BRA", "ARG")

gfs <- gfs |>
  filter(country %in% gfs_mode_trim)

wp_mode_df <- get_window_mode_gfs(gfs, "LIFE_SAT", "survey_weight")

saveRDS(wp_mode_df, here("results", "wp_mode_df.rds"))

wp_mode_df |>
  dplyr::select(-weight_name) |>
  pivot_wider(
    id_cols = country,
    names_from = survey_mode,
    values_from = prop_window
  ) |>
  mutate(country = case_when(
    country == "ARG" ~ "Argentina",
    country == "BRA" ~ "Brazil",
    country == "MEX" ~ "Mexico",
    country == "EGY" ~ "Egypt",
    country == "IND" ~ "India",
    country == "IDN" ~ "Indonesia",
    country == "KEN" ~ "Kenya",
    country == "NGA" ~ "Nigeria",
    country == "PHL" ~ "Philippines",
    country == "ZAF" ~ "South Africa",
    country == "TZA" ~ "Tanzania",
    country == "TUR" ~ "Turkey",
    .default = NA
  )) |>
  dplyr::select(country, CAWI, CATI) |>
  arrange(desc(CAWI)) |>
  mutate(across(where(is.numeric), ~ round(.x * 100, 1))) |>
  xtable(digits = 1) |>
  print(include.rownames = FALSE)

## for WP response rate in smooth countries
gfs0 <- readRDS(here("data", "gfs_clean.rds")) |>
  filter(country == "DEU" | country == "HKG")

wp_mode_df0 <- get_window_mode_gfs(gfs0, "LIFE_SAT", "survey_weight")

############################
## GET CALIBRATION WEIGHTS
############################



gfs_mode_trim <- c("IND", "TZA", "EGY",
                   "KEN", "IDN", "PHL",
                   "NGA", "TUR", "ZAF",
                   "MEX", "BRA", "ARG")

gfs <- readRDS(here("data", "gfs_clean.rds")) |>
  select(GENDER, LIFE_SAT, EDUCATION_3, EMPLOYMENT, INCOME_QUINTILE,
         MARITAL_STATUS, OWN_RENT_HOME, URBAN_RURAL, age_group, MODE_RECRUIT,
         country, survey_mode, survey_weight) |>
  na.omit() |>
  filter(country %in% gfs_mode_trim,
         survey_mode != "CAPI") |>
  mutate(gender = case_when(
    GENDER == 1 ~ "1. Male",
    GENDER == 2 ~ "2. Female",
    GENDER == 3 ~ "3. Other"
  ),
  educ = case_when(
    EDUCATION_3 == 1 ~ "1. Up to 8",
    EDUCATION_3 == 2 ~ "2. 9-15",
    EDUCATION_3 == 3 ~ "3. 16+"
  ),
  emp = case_when(
    EMPLOYMENT == 1 ~ "1. Employed for an employer",
    EMPLOYMENT == 2 ~ "2. Self-employed",
    EMPLOYMENT == 3 ~ "3. Retired",
    EMPLOYMENT == 4 ~ "4. Student",
    EMPLOYMENT == 5 ~ "5. Homemaker",
    EMPLOYMENT == 6 ~ "6. Unemployed and looking for a job",
    EMPLOYMENT == 7 ~ "7. None of these/Other"
  ),
  inc_q = case_when(
    INCOME_QUINTILE == 5 ~ "5. Top quintile",
    INCOME_QUINTILE == 4 ~ "4. Second quintile",
    INCOME_QUINTILE == 3 ~ "3. Third quintile",
    INCOME_QUINTILE == 2 ~ "2. Fourth quintile",
    INCOME_QUINTILE == 1 ~ "1. Bottom quintile",
  ),
  marital_status = case_when(
    MARITAL_STATUS == 1 ~ "Single / Never married",
    MARITAL_STATUS == 2 ~ "Married",
    MARITAL_STATUS == 3 ~ "Separated",
    MARITAL_STATUS == 4 ~ "Divorced",
    MARITAL_STATUS == 5 ~ "Widowed",
    MARITAL_STATUS == 6 ~ "Domestic partner"
  ),
  urban = case_when(
    URBAN_RURAL == 1 ~ "Rural",
    URBAN_RURAL == 2 ~ "Small town or village",
    URBAN_RURAL == 3 ~ "Large city",
    URBAN_RURAL == 4 ~ "Suburb"
  ),
  recruit_mode = case_when(
    MODE_RECRUIT == 1 ~ "CAPI",
    MODE_RECRUIT == 2 ~ "CATI",
    MODE_RECRUIT == 3 ~ "CAWI",
  ))

gfs <- map(.x = unique(gfs$country),
           .f = ~get_common_support_var(country_name = .x)) |>
  bind_rows()

weighted_df <- map(.x = unique(gfs$country),
                   .f = ~get_country_weights(country_name = .x, verbose = TRUE)) |>
  bind_rows()

saveRDS(weighted_df, here("results", "reweighted_mode.rds"))



####
mode_counts <- gfs |>
  filter(common_support == 1) |>
  group_by(country, survey_mode) |>
  summarize(count = n()) |>
  pivot_wider(
    names_from  = survey_mode,
    values_from = count,
    names_prefix = "count_"
  ) |>
  mutate(target_phone = ifelse(count_CATI > count_CAWI, 1, 0))

## getting multical weights for all countries
weighted_mc_df <- map(.x = gfs_mode_trim,
                      .f = ~get_country_weights_mc(country_name = .x, verbose = TRUE)) |>
  bind_rows()

saveRDS(weighted_mc_df, here("results", "reweighted_mode_mc.rds"))


## creating raking tabs
weight_names <- c("linear_weights", "rake_weights", 
                  "trimmed_lin_weights", "trimmed_rake_weights")

reweighted_wp_props <- map(.x = weight_names,
                           .f = ~get_window_mode_gfs(weighted_df, "LIFE_SAT", weight_name = .x)) |>
  bind_rows() |>
  pivot_wider(
    id_cols = c(country, weight_name),
    names_from = survey_mode,
    values_from = c(prop_window, prop_window_wtd)
  ) |>
  mutate(country = case_when(
    country == "ARG" ~ "Argentina",
    country == "BRA" ~ "Brazil",
    country == "MEX" ~ "Mexico",
    country == "EGY" ~ "Egypt",
    country == "IND" ~ "India",
    country == "IDN" ~ "Indonesia",
    country == "KEN" ~ "Kenya",
    country == "NGA" ~ "Nigeria",
    country == "PHL" ~ "Philippines",
    country == "ZAF" ~ "South Africa",
    country == "TZA" ~ "Tanzania",
    country == "TUR" ~ "Turkey",
    .default = NA
  ))

tables <- imap(.x = unique(reweighted_wp_props$weight_name), 
               .f = ~get_wp_tab(weight_val = .x))

walk(tables, print, include.rownames = FALSE)

## creating multical tabs
weight_names <- c("multical_weights", "trimmed_mult_weights")

reweighted_wp_props <- map(.x = weight_names,
                           .f = ~get_window_mode_gfs(weighted_mc_df, "LIFE_SAT", weight_name = .x)) |>
  bind_rows() |>
  pivot_wider(
    id_cols = c(country, weight_name),
    names_from = survey_mode,
    values_from = c(prop_window, prop_window_wtd)
  ) |>
  mutate(country = case_when(
    country == "ARG" ~ "Argentina",
    country == "BRA" ~ "Brazil",
    country == "MEX" ~ "Mexico",
    country == "EGY" ~ "Egypt",
    country == "IND" ~ "India",
    country == "IDN" ~ "Indonesia",
    country == "KEN" ~ "Kenya",
    country == "NGA" ~ "Nigeria",
    country == "PHL" ~ "Philippines",
    country == "ZAF" ~ "South Africa",
    country == "TZA" ~ "Tanzania",
    country == "TUR" ~ "Turkey",
    .default = NA
  ))

web_target_df <- reweighted_wp_props |>
  filter(country != "Argentina", country != "Brazil", country != "Mexico")

tables <- imap(.x = unique(web_target_df$weight_name), 
               .f = ~get_wp_tab(df = web_target_df, weight_val = .x))

walk(tables, print, include.rownames = FALSE)

phone_target_df <- reweighted_wp_props |>
  filter(country == "Argentina" | country == "Brazil" | country == "Mexico")

tables <- imap(.x = unique(phone_target_df$weight_name), 
               .f = ~get_wp_tab(df = phone_target_df, weight_val = .x))

walk(tables, print, include.rownames = FALSE)