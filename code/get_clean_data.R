library(tidyverse)
library(here)
library(haven)

### WVS

wvs <- readRDS(here("data", "WVS_Cross-National_Wave_7_rds_v6_0.rds"))

wvs <- wvs |>
  select(Q48, Q49, Q50, Q90, Q106, Q107, Q108,
         Q109, Q110, Q112, Q120, Q158, Q159, Q160,
         Q161, Q162, Q163, Q164, Q176, Q177, Q178, Q179, 
         Q180, Q181, Q182, Q183, Q184, Q185, Q186,
         Q187, Q188, Q189, Q190, Q191, Q192, Q193,
         Q194, Q195, Q240, Q241, Q242, Q243, Q244,
         Q245, Q246, Q247, Q248, Q249, Q250, Q251, 
         Q252, Q283, Q288, B_COUNTRY_ALPHA, Q_MODE, W_WEIGHT) |>
  zap_labels() |>
  mutate(across(c(Q48, Q49, Q50, Q90, Q106, Q107, Q108,
                  Q109, Q110, Q112, Q120, Q158, Q159, Q160,
                  Q161, Q162, Q163, Q164, Q176, Q177, Q178, Q179, 
                  Q180, Q181, Q182, Q183, Q184, Q185, Q186,
                  Q187, Q188, Q189, Q190, Q191, Q192, Q193,
                  Q194, Q195, Q240, Q241, Q242, Q243, Q244,
                  Q245, Q246, Q247, Q248, Q249, Q250, Q251, 
                  Q252, Q283, Q288),
                ~ case_when(. < 0 ~ NaN, .default = .)),
         Q_MODE = case_when(
           Q_MODE == 1 ~ "CAPI",
           Q_MODE == 2 ~ "PAPI",
           Q_MODE == 3 ~ "CAWI",
           Q_MODE == 4 ~ "Mail",
           Q_MODE == 5 ~ "CATI",
           Q_MODE == 6 ~ "Web",
           .default = NA
         )) |>
  rename(free_choice = Q48,
         life_sat = Q49,
         finance_sat = Q50,
         org_democratic = Q90,
         ind_effort = Q106,
         govt_own = Q107,
         ind_responsible = Q108,
         comp_harm = Q109,
         luck_more_imp = Q110,
         my_country_corrupt = Q112,
         bribe_risk = Q120,
         science_better = Q158,
         science_opp = Q159,
         faith_better = Q160,
         science_immoral = Q161,
         science_unimport = Q162,
         science_world = Q163,
         god_import = Q164,
         today_moral = Q176,
         govt_benefit = Q177,
         avoid_fare = Q178,
         steal_prop = Q179,
         cheat_tax = Q180,
         accept_bribe = Q181,
         homosexual = Q182,
         prostitute = Q183,
         abortion = Q184,
         divorce = Q185,
         pre_marital = Q186,
         suicide = Q187,
         euthanasia = Q188,
         husband_abuse = Q189,
         parents_abuse = Q190,
         violence = Q191,
         terror = Q192,
         casual_sex = Q193,
         poli_violence = Q194,
         death_penalty = Q195,
         right_wing = Q240,
         tax_rich = Q241,
         theocracy = Q242,
         free_elec = Q243,
         unemploy_ins = Q244,
         military_dict = Q245,
         civil_rights = Q246,
         welf_state = Q247,
         obey = Q248,
         gender_equal = Q249,
         democrat_import = Q250,
         how_democrat = Q251,
         poli_sat = Q252,
         father_job_dont_use = Q283,
         income_group_dont_use = Q288,
         country = B_COUNTRY_ALPHA,
         survey_mode = Q_MODE,
         survey_weight = W_WEIGHT) |>
  mutate(country = case_when(
    country == "NIR" ~ "GBR", ## we merge Northern Ireland w/ the UK because 
    .default = country        ## the GDP dataset only includes data on the combined entity
  ))

saveRDS(wvs, here("data", "wvs_clean.rds"))

rm(wvs)

### GWP

gwp <- read_sav(here("data", "2023_GWP.sav"))

gwp |>
  dplyr::count(COUNTRY_ISO3) |>
  print(n = 142)

gwp <- gwp |>
  dplyr::select(WGT, COUNTRY_ISO3,
         WP16, WP17, WP18, MODE) |>
  mutate(MODE = case_when(
    MODE == 1 ~ "In-Person",
    MODE == 2 ~ "Telephone",
    MODE == 3 ~ "Web",
    .default = NA
  )) |>
  zap_labels() |>
  rename(survey_weight = WGT,
         country = COUNTRY_ISO3,
         cantril_today = WP16,
         cantril_past = WP17,
         cantril_future = WP18,
         survey_mode = MODE) |>
  mutate(across(c(cantril_today, cantril_past, cantril_future),
                ~ case_when(. == 98 | . == 99 ~ NaN, .default = .)))

saveRDS(gwp, here("data", "gwp_clean.rds"))
rm(gwp)

### GFS

library(Rglobalflourishing)

load_packages()

# global options
options(
  survey.lonely.psu = "certainty")

VALUES_DEFINING_UPPER_CATEGORY <- c(NULL)
VALUES_DEFINING_LOWER_CATEGORY <- c(NULL)
FORCE_BINARY <- FALSE
FORCE_CONTINUOUS <- FALSE

method.income <- ""
wgt <- "ANNUAL_WEIGHT1"
strata <- "STRATA"
psu <- "PSU"
list.composites <- NULL


df.original <- haven::read_sav(here("data", "gfs_all_countries_wave1.SAV"))

df.original <- df.original |>
  dplyr::mutate(
    COUNTRY = recode_labels(COUNTRY, "COUNTRY"),
    COUNTRY = factor(COUNTRY),
    COUNTRY2 = COUNTRY
  ) 

df.original <- haven::zap_labels(df.original)

## ============================================================================================ ##
## ====== CREATE COMPOSITES =================================================================== ##
# Create composites IF any have been specified in the outcome_variables file
if (!is.null(list.composites)) {
    LIST.OUTCOME.COMPOSITES <- list.composites[["LIST.OUTCOME.COMPOSITES0"]]
    LIST.COMPOSITE.COMBINE.METHOD <- list.composites[["LIST.COMPOSITE.COMBINE.METHOD0"]]
    COMPOSITE.VEC <- list.composites[["COMPOSITE.VEC0"]]

  for (i in 1:length(LIST.OUTCOME.COMPOSITES)) {
    # create a temporary variable then rename
    if (LIST.COMPOSITE.COMBINE.METHOD[[i]] == "mean") {
      df.original <- df.original |>
        dplyr::mutate(
          temp.var.i = rowMeans(
            dplyr::across(all_of(LIST.OUTCOME.COMPOSITES[[i]]), \(x){
              x <- dplyr::case_when(x %in% get_missing_codes(cur_column()) ~ NA, .default = x)
              x <- recode_to_type(x, cur_column())
              x <- reorder_levels(x, cur_column())
              x <- recode_to_numeric(x, cur_column())
              x
            }),
            na.rm = FALSE
          )
        )
    }
    if (LIST.COMPOSITE.COMBINE.METHOD[[i]] == "sum") {
      df.original <- df.original |>
        dplyr::mutate(
          temp.var.i = rowSums(
            dplyr::across(all_of(LIST.OUTCOME.COMPOSITES[[i]]), \(x){
              x <- dplyr::case_when(x %in% get_missing_codes(cur_column()) ~ NA, .default = x)
              x <- recode_to_type(x, cur_column())
              x <- reorder_levels(x, cur_column())
              x <- recode_to_numeric(x, cur_column(), TRUE)
              x
            }),
            na.rm = FALSE
          )
        )
    }
    colnames(df.original)[length(colnames(df.original))] <- COMPOSITE.VEC[i]
  }
}
## ============================================================================================ ##
## ====== VARIABLE RECODING =================================================================== ##

df.original <- df.original |>
  mutate(
    dplyr::across(
      !(any_of(c("COUNTRY",
                 "INCOME", "INCOME_QUINTILE",
                 "SELFID1", "SELFID2"
      ))
      ), \(x){
        x <- dplyr::case_when(x %in% get_missing_codes(cur_column()) ~ NA, .default = x)
        x <- recode_labels(x, cur_column())
        x <- recode_to_type(x, cur_column())
        x
      }, .names = "{.col}")
  )

## ============================================================================================ ##
## ====== RECODE DEMOGRAPHIC VARIABLES ======================================================== ##

df.original <- df.original |>
  mutate(
    AGE_GRP = recode_labels(AGE, "AGE_GRP"),
    AGE_GRP = recode_to_type(AGE_GRP, "AGE_GRP"),
    RACE1 = recode_labels(SELFID1, "SELFID1"),
    RACE2 = recode_labels(SELFID2, "SELFID2"),
    RACE1_PLURALITY = recode_race_to_plurality(RACE1, COUNTRY2),
    RACE2_PLURALITY = recode_race_to_plurality(RACE2, COUNTRY2)
  )

## ============================================================================================ ##
## ====== RECODING INCOME DATA =============================================================== ##

income.quintiles <- df.original  |>
  select(
    dplyr::all_of(c("COUNTRY", "INCOME", wgt, strata, psu))
  ) |>
  mutate(
    across(INCOME,\(x){
      case_when(
        x < 0 ~ NA,
        x > 9900 ~ NA,
        x == 9900 ~ 0,
        .default=x
      )
    })
  ) |>
  group_by(COUNTRY) |>
  nest() |>
  mutate(
    svy.data = map(data, \(x){
      svydesign(data=x, ids=~(!!as.name(psu)), strata=~(!!as.name(strata)), weights=~(!!as.name(wgt)))
    }),
    quintiles_w1 = map(svy.data, \(x){
      svyquantile(~INCOME, design=x, quantiles=c(0.20,0.40,0.60,0.80), na.rm = TRUE)
    })
  ) |>
  select(COUNTRY, quintiles_w1)

df.original <- df.original |>
  group_by(COUNTRY2) |>
  nest() |>
  mutate(
    data = map(data, \(x){
      cur.country = x$COUNTRY[1]
      
      tmp.quintiles <- income.quintiles |>
        filter(COUNTRY == cur.country)
      
      tmp.quintiles.w1 <- tmp.quintiles$quintiles_w1[[1]][[1]]
      
      x <- x |>
        mutate(
          INCOME_QUINTILE = case_when(
            INCOME >= tmp.quintiles.w1["0.8",1] ~ 5,
            INCOME >= tmp.quintiles.w1["0.6",1] & INCOME < tmp.quintiles.w1["0.8",1] ~ 4,
            INCOME >= tmp.quintiles.w1["0.4",1] & INCOME < tmp.quintiles.w1["0.6",1] ~ 3,
            INCOME >= tmp.quintiles.w1["0.2",1] & INCOME < tmp.quintiles.w1["0.4",1] ~ 2,
            INCOME < tmp.quintiles.w1["0.2",1] ~ 1
          )
        )
      if(method.income=="quintiles.top.fixed"){
        x <- x |>
          mutate(
            INCOME_QUINTILE = case_when(
              INCOME_QUINTILE == 5 ~ 1,
              INCOME_QUINTILE %in% 1:4 ~ 0
            )
          )
      }
      x
    }),
    data = map(data, \(x){
      x |>
        mutate(
          INCOME = recode_labels(INCOME, "INCOME")
        )
    })
  ) |>
  unnest(c(data)) |>
  ungroup()



OUTCOME.VEC <- get_variable_codes(what = 'OUTCOME.VEC')[1:82]
DEMOGRAPHICS.CHILDHOOD.PRED.VEC <-  c(
  get_variable_codes("DEMOGRAPHIC.VARS"),
  get_variable_codes("RETROSPECTIVE.VARS")
)


RECODE.DEFAULTS <- list(
  #FOCAL_PREDICTOR = FOCAL_PREDICTOR,
  DEMOGRAPHICS.CHILDHOOD.PRED.VEC = DEMOGRAPHICS.CHILDHOOD.PRED.VEC,
  OUTCOME.VEC = OUTCOME.VEC,
  FORCE_BINARY = FORCE_BINARY,
  FORCE_CONTINUOUS = FORCE_CONTINUOUS,
  VALUES_DEFINING_UPPER_CATEGORY = VALUES_DEFINING_UPPER_CATEGORY,
  VALUES_DEFINING_LOWER_CATEGORY = VALUES_DEFINING_LOWER_CATEGORY,
  USE_DEFAULT = !(FORCE_BINARY | FORCE_CONTINUOUS)
)

list.default <- RECODE.DEFAULTS

df.original <- df.original |>
  group_by(COUNTRY) |>
  mutate(
    across((where(is.factor) & -COUNTRY2) | 
             (where(is.character) & -COUNTRY2), \(x){
               x <- sub("\\..*", "", x)
               case_when(x == "(Missing)" ~ NA, .default = x) |>
                 as.numeric(x)
             })
  ) |>
  dummy_cols(
    select_columns = c(
      "SVCS_MOTHER",
      "SVCS_FATHER",
      "MOTHER_RELATN",
      "MOTHER_LOVED",
      "FATHER_RELATN",
      "FATHER_LOVED",
      "MARITAL_STATUS"
    ),
    ignore_na = T
  ) |>
  mutate(
    COV_AGE_GRP = recode_labels(AGE, "AGE_GRP"),
    COV_AGE_GRP = recode_to_type(COV_AGE_GRP, "AGE_GRP"),
    across(any_of(c(list.default[["DEMOGRAPHICS.CHILDHOOD.PRED.VEC"]])), \(x){
      x <- recode_labels(x, cur_column(), include.value = FALSE)
      x <- case_when(x == "(Missing)" ~ NA, .default = x) # needed for Abused and other 100% missing variable sin some countries
      x <- str_sub(x, 4, -1) # removed the numbers
      x <- str_replace_all(x, "\\n", "")
      x <- str_trim(x)
      x <- recode_to_type(x, cur_column())
      x
    }, .names = "COV_{.col}"),
    COV_MOTHER_RELATN = case_when(MOTHER_RELATN_1 == 1 | MOTHER_RELATN_2 == 1 ~ "Very/somewhat good", .default = "Very/somewhat bad"),
    COV_MOTHER_RELATN = factor(COV_MOTHER_RELATN),
    COV_FATHER_RELATN = case_when(FATHER_RELATN_1 == 1 | FATHER_RELATN_2 == 1 ~ "Very/somewhat good", .default = "Very/somewhat bad"),
    COV_FATHER_RELATN = factor(COV_FATHER_RELATN),
    COV_MOTHER_NA = case_when(SVCS_MOTHER_97 == 1 | MOTHER_RELATN_97 == 1 | MOTHER_LOVED_97 == 1 ~ 1, .default = 0),
    COV_FATHER_NA = case_when(SVCS_FATHER_97 == 1 | FATHER_RELATN_97 == 1 | FATHER_LOVED_97 == 1 ~ 1, .default = 0),
    
    # Other basic setup to make things easier later...
    RACE = recode_labels(SELFID1, "SELFID1", include.value = FALSE),
    MARITAL_STATUS_EVER_MARRIED = case_when(MARITAL_STATUS %in% c(2:5) ~ 1, .default = 0),
    COUNTRY2 = COUNTRY
  )

#all.equal(df.original[,2:ncol(df.original)], df.original.test[,2:ncol(df.original)])

df.original <- df.original |>
  dplyr::select(COUNTRY2, COUNTRY, DOI_ANNUAL, MODE_ANNUAL, MODE_RECRUIT,
                AGE, BELONGING, BORN_COUNTRY, CONTENT, EDUCATION_3, EMPLOYMENT, EXPECT_GOOD, 
                EXPENSES, FREEDOM, GENDER, GIVE_UP, GRATEFUL, HAPPY, 
                HOPE_FUTURE, INCOME, INCOME_QUINTILE, LIFE_PURPOSE, LIFE_SAT, 
                LONELY, MARITAL_STATUS, MENTAL_HEALTH, OWN_RENT_HOME, 
                PEOPLE_HELP, PHYSICAL_HLTH, PROMOTE_GOOD, SAT_RELATNSHP, 
                SHOW_LOVE, URBAN_RURAL, WB_FIVEYRS, WB_TODAY, WORRY_SAFETY, 
                WORTHWHILE, ANNUAL_WEIGHT1, STRATA, PSU, NUM_CHILDREN,
                HEALTH_GROWUP, TRUST_PEOPLE, APPROVE_GOVT, INCOME_DIFF, OBEY_LAW) |>
  mutate(country = as.character(COUNTRY),
         survey_weight = ANNUAL_WEIGHT1,
         survey_mode = MODE_ANNUAL,
         survey_month = format(as.Date(DOI_ANNUAL), "%B"))

df.original <- df.original |>
  mutate(country = case_when(
    country == "Sweden" ~ "SWE",
    country == "United Kingdom" ~ "GBR",
    country == "Germany" ~ "DEU",
    country == "Argentina" ~ "ARG",
    country == "Spain" ~ "ESP",
    country == "Brazil" ~ "BRA",
    country == "Mexico" ~ "MEX",
    country == "Australia" ~ "AUS",
    country == "Egypt" ~ "EGY",
    country == "India" ~ "IND",
    country == "Indonesia" ~ "IDN",
    country == "Israel" ~ "ISR",
    country == "Japan" ~ "JPN",
    country == "Kenya" ~ "KEN",
    country == "Nigeria" ~ "NGA",
    country == "Philippines" ~ "PHL",
    country == "Poland" ~ "POL",
    country == "South Africa" ~ "ZAF",
    country == "Tanzania" ~ "TZA",
    country == "Turkey" ~ "TUR",
    country == "United States" ~ "USA",
    country == "Hong Kong" ~ "HKG",
    .default = NA
  )) |>
  mutate(survey_mode = case_when(
    survey_mode == 1 ~ "CAPI",
    survey_mode == 2 ~ "CATI",
    survey_mode == 3 ~ "CAWI",
    .default = NA
  )) |>
  filter(!is.na(country))

## adding age group

df.original <- df.original |>
  mutate(age_group = case_when(
    AGE >= 18 & AGE < 25 ~ "1. 18-24",
    AGE >= 25 & AGE < 35 ~ "2. 25-34",
    AGE >= 35 & AGE < 45 ~ "3. 35-44",
    AGE >= 45 & AGE < 55 ~ "4. 45-54",
    AGE >= 55 & AGE < 65 ~ "5. 55-64",
    AGE >= 65 & AGE < 75 ~ "6. 65-74",
    AGE >= 75 & AGE < 85 ~ "7. 75-84",
    AGE >= 85 & AGE < 100 ~ "8. 85+",
    .default = "Missing"
  ),
  flourish = rowMeans(across(c(LIFE_SAT, HAPPY, PHYSICAL_HLTH, MENTAL_HEALTH, 
                               WORTHWHILE, LIFE_PURPOSE, PROMOTE_GOOD, GIVE_UP, 
                               CONTENT, SAT_RELATNSHP, EXPENSES, WORRY_SAFETY),\(x){
    case_when(x %in% 0:10 ~ x)
  }), na.rm=FALSE))

saveRDS(df.original, here("data", "gfs_clean.rds"))

rm(list = ls())

## GDP

country_codes <- read_csv(here("data", "wikipedia-iso-country-codes.csv"))
colnames(country_codes) <- c("country", "iso2", "iso3", "num_code", "iso_long")

country_codes <- country_codes |>
  select(country, iso3) |>
  mutate(country = case_when(
    country == "Bolivia, Plurinational State of" ~ "Bolivia",
    country == "Congo, the Democratic Republic of the" ~ "Democratic Republic of Congo",
    country == "Czechia" ~ "Czech Republic",
    country == "Libyan Arab Jamahiriya" ~ "Libya",
    country == "Korea, Republic of" ~ "South Korea",
    country == "Tanzania, United Republic of" ~ "Tanzania",
    country == "Venezuela, Bolivarian Republic of" ~ "Venezuela",
    .default = country
  ))

continents <- read_csv(here("data", "country-and-continent-codes-list-csv.csv")) |>
  select(Continent_Name, Three_Letter_Country_Code) |>
  rename(continent = Continent_Name,
         iso3 = Three_Letter_Country_Code) |>
  filter(!(iso3 == "ARM" & continent == "Europe"),
         !(iso3 == "TUR" & continent == "Europe"),
         !(iso3 == "AZE" & continent == "Europe"))

country_codes <- full_join(country_codes, continents, by = "iso3")

dev_df <- read_csv(here("data", "Dim_Countries_Hierarchy_UnctadStat_All_Flat.csv"))

dev_df <- dev_df |>
  filter(Parent_Label == "Developing economies" |
           Parent_Label == "Developed economies" |
           Parent_Label == "LDCs (Least developed countries)") |>
  rename(UN_class = Parent_Label,
         country = Child_Label) |>
  select(UN_class, country) |>
  mutate(country = case_when(
    country == "Bolivia (Plurinational State of)" ~ "Bolivia",
    country == "Dem. Rep. of the Congo" ~ "Democratic Republic of Congo",
    country == "Czechia" ~ "Czech Republic",
    country == "China, Hong Kong SAR" ~ "Hong Kong",
    country == "Iran (Islamic Republic of)" ~ "Iran, Islamic Republic of",
    country == "Venezuela (Bolivarian Rep. of)" ~ "Venezuela",
    country == "Turkiye" ~ "Turkey",
    country == "United Republic of Tanzania" ~ "Tanzania",
    country == "Republic of Korea" ~ "South Korea",
    country == "Netherlands (Kingdom of the)" ~ "Netherlands",
    .default = country
  ))

ldc_vec <- dev_df |>
  filter(UN_class == "LDCs (Least developed countries)") |>
  select(country) |>
  unlist() |>
  unname()

dev_df <- dev_df |>
  filter(!(UN_class == "Developing economies" & country %in% ldc_vec))

country_codes <- left_join(country_codes, dev_df, by = "country")

gdp <- read_csv(here("data", "gdp.csv"))

colnames(gdp) <- c("country", "year", "unit", "gdp_per_cap")

gdp <- gdp |>
  select(country, gdp_per_cap) |>
  mutate(country = case_when(
    country == "Bolivia (Plurinational State of)" ~ "Bolivia",
    country == "China (mainland)" ~ "China",
    country == "China, Hong Kong SAR" ~ "Hong Kong",
    country == "Czechia" ~ "Czech Republic",
    country == "Democratic Republic of the Congo" ~ "Democratic Republic of Congo",
    country == "Republic of Korea" ~ "South Korea",
    country == "Türkiye" ~ "Turkey",
    country == "United Kingdom of Great Britain and Northern Ireland" ~ "United Kingdom",
    country == "United Republic of Tanzania: Mainland" ~ "Tanzania",
    country == "Venezuela (Bolivarian Republic of)" ~ "Venezuela",
    .default = country
  ))

gdp <- left_join(country_codes, gdp, by = "country")

gdp <- gdp |>
  na.omit() |>
  select(-country) |>
  rename(country = iso3) |>
  mutate(log_gdp = log(gdp_per_cap),
         UN_class = case_when(
           UN_class == "LDCs (Least developed countries)" ~ "Least developed",
           UN_class == "Developing economies" ~ "Developing",
           UN_class == "Developed economies" ~ "Developed",
           .default = NA
         ))

saveRDS(gdp, here("data", "gdp.rds"))

rm(list = ls())
