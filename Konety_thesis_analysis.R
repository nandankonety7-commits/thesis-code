# =============================================================================
# Fragmented Tongues, Unequal States:
# Linguistic Diversity and Public Goods Provision in India
#
# Author:  Nandan Konety
# Purpose: Constructs state-level panel dataset and estimates regressions
#          examining the relationship between linguistic/religious
#          fractionalization and public goods spending (education, health)
#          and economic growth across Indian states, 2011-2019.
#
# Data sources:
#   - Census of India 2001 & 2011, Table C-16 (Population by Mother Tongue)
#   - Census of India 2011, Table C-1 (Population by Religious Community)
#   - Census of India 2011, Primary Census Abstracts (age structure, urbanization)
#   - Reserve Bank of India / CSO: Net State Domestic Product (NSDP),
#     constant prices, 2004-2024
#   - National Health Accounts (NHA): Government Health Expenditure as % GSDP,
#     state-level, 2014-15 to 2019-20
#   - RBI/Ministry of Finance: State education expenditure as % GSDP
#
# Output:  Regression tables (Tables 1-6), robustness tables (A-D),
#          coefficient plot, and summary statistics saved as .png to RESULTS_DIR
#
# To run: Set DATA_ROOT and RESULTS_DIR in the CONFIG section below, then
#         source the full script. All other paths are derived automatically.
# =============================================================================


# =============================================================================
# 0. PACKAGES
# =============================================================================

library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(tibble)
library(ggplot2)
library(corrplot)
library(car)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(viridis)
library(knitr)
library(kableExtra)
library(fixest)
library(broom)
library(modelsummary)
library(gt)

rm(list = ls())


# =============================================================================
# 1. CONFIG  –  Set your paths here; nothing else in the script needs editing
# =============================================================================

DATA_ROOT   <- "~/Documents/poli thesis/data"
RESULTS_DIR <- "~/Documents/poli thesis/RESULTS/updated results"

PATH_C16_2011   <- file.path(DATA_ROOT, "2011 census c 16 table.XLSX")
PATH_C16_2001   <- file.path(DATA_ROOT, "2001 languages")
PATH_NSDP       <- file.path(DATA_ROOT, "gdp", "nsdp 04-24 constant prices.XLSX")
PATH_RELIGION   <- file.path(DATA_ROOT, "religion", "2011_religion.XLS")
PATH_AGE        <- file.path(DATA_ROOT, "population", "age_2011.xls")
PATH_PCA        <- file.path(DATA_ROOT, "population", "DDW_PCA0000_2011_Indiastatedist.xlsx")
PATH_NHA        <- file.path(DATA_ROOT, "health", "pdfs", "exported data")

dir.create(RESULTS_DIR, recursive = TRUE, showWarnings = FALSE)


# =============================================================================
# 2. HELPER FUNCTIONS
# =============================================================================

clean_area_name <- function(x) {
  x %>%
    as.character() %>%
    str_remove_all("[\\d-]") %>%
    str_remove_all("(?i)\\bstate\\b") %>%
    str_replace_all(fixed("."), " ") %>%
    str_squish() %>%
    str_to_lower() %>%
    str_replace_all("(?i)\\borissa\\b",            "odisha") %>%
    str_replace_all("(?i)\\bn c t of delhi\\b",    "nct of delhi") %>%
    str_replace_all("(?i)\\bdelhi\\b",             "nct of delhi") %>%
    str_replace_all("(?i)\\buttaranchal\\b",        "uttarakhand") %>%
    str_replace_all("(?i)\\bpondicherry\\b",        "puducherry")
}

clean_c16_2001_file <- function(path) {
  raw <- read_excel(
    path,
    skip        = 5,
    col_names   = FALSE,
    .name_repair = "minimal",
    trim_ws     = TRUE
  )

  std_names <- c(
    "table name", "state code", "district code", "sub district code",
    "area name", "mother tongue code", "mother tongue name",
    "total population", "total male", "total female",
    "total rural", "rural male", "rural female",
    "total urban", "urban male", "urban female"
  )
  n_set <- min(length(std_names), ncol(raw))
  names(raw)[seq_len(n_set)] <- std_names[seq_len(n_set)]

  raw %>%
    mutate(across(
      c(`state code`, `district code`, `mother tongue code`, `total population`),
      ~ parse_number(as.character(.x))
    )) %>%
    filter(`district code` == 0) %>%
    select(`area name`, `state code`, `mother tongue code`,
           `mother tongue name`, `total population`) %>%
    mutate(source_file = basename(path))
}


# =============================================================================
# 3. CENSUS 2011: LINGUISTIC FRACTIONALIZATION
# =============================================================================

c16 <- read_excel(PATH_C16_2011, sheet = 1)

colnames(c16)[colnames(c16) == "C-16 POPULATION BY MOTHER TONGUE"] <- "table name"
colnames(c16)[colnames(c16) == "...2"]  <- "state code"
colnames(c16)[colnames(c16) == "...3"]  <- "district code"
colnames(c16)[colnames(c16) == "...4"]  <- "sub district code"
colnames(c16)[colnames(c16) == "...5"]  <- "area name"
colnames(c16)[colnames(c16) == "...6"]  <- "mother tongue code"
colnames(c16)[colnames(c16) == "...7"]  <- "mother tongue name"
colnames(c16)[colnames(c16) == "...8"]  <- "total population"
colnames(c16)[colnames(c16) == "...9"]  <- "total male"
colnames(c16)[colnames(c16) == "...10"] <- "total female"
colnames(c16)[colnames(c16) == "...11"] <- "total rural"
colnames(c16)[colnames(c16) == "...12"] <- "rural male"
colnames(c16)[colnames(c16) == "...13"] <- "rural female"
colnames(c16)[colnames(c16) == "...14"] <- "total urban"
colnames(c16)[colnames(c16) == "...15"] <- "urban male"
colnames(c16)[colnames(c16) == "...16"] <- "urban female"

c16 <- c16[-c(1:5), ]

c16 <- c16 %>%
  select(`area name`, `state code`, `mother tongue code`,
         `mother tongue name`, `total population`) %>%
  mutate(
    `area name`        = clean_area_name(`area name`),
    mt                 = str_squish(str_remove_all(`mother tongue name`, "\\d+")),
    mt_c               = as.integer(`mother tongue code`),
    `total population` = as.numeric(as.character(`total population`))
  )

c16 <- c16 %>%
  mutate(
    language_code_bucket = ifelse(
      !is.na(mt_c) & mt_c >= 1000,
      (mt_c %/% 1000) * 1000,
      NA_integer_
    )
  )

lang_lookup <- c16 %>%
  filter(!is.na(mt_c), mt_c %% 1000 == 0) %>%
  count(mt_c, mt, name = "n", sort = TRUE) %>%
  group_by(mt_c) %>%
  slice_max(n, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(language_code_bucket = mt_c, language_name = mt)

c16 <- c16 %>%
  left_join(lang_lookup, by = "language_code_bucket") %>%
  mutate(
    mt = if_else(
      !is.na(mt_c) & mt_c %% 1000 == 0 & !str_detect(mt, "_total$"),
      paste0(mt, "_total"), mt
    ),
    language_name = if_else(
      !is.na(language_name) & mt_c %% 1000 == 0 & !str_detect(language_name, "_total$"),
      paste0(language_name, "_total"), language_name
    )
  )

state_pop_2011 <- c16 %>%
  filter(!is.na(mt_c), mt_c %% 1000 == 0) %>%
  group_by(`area name`) %>%
  summarise(state_pop = sum(`total population`, na.rm = TRUE), .groups = "drop")

c16 <- c16 %>%
  left_join(state_pop_2011, by = "area name") %>%
  group_by(`area name`) %>%
  mutate(proportion = `total population` / state_pop) %>%
  ungroup() %>%
  mutate(prop_squared = proportion^2) %>%
  select(-`mother tongue name`, -`mother tongue code`)

lf_lang_2011 <- c16 %>%
  filter(!is.na(mt_c), mt_c %% 1000 == 0) %>%
  group_by(`area name`) %>%
  summarise(lf_lang_2011 = 1 - sum(prop_squared, na.rm = TRUE), .groups = "drop")

lf_mt_2011 <- c16 %>%
  filter(!is.na(mt_c), mt_c %% 1000 != 0) %>%
  group_by(`area name`) %>%
  summarise(lf_mt_2011 = 1 - sum(prop_squared, na.rm = TRUE), .groups = "drop")

lf_2011 <- left_join(lf_lang_2011, lf_mt_2011, by = "area name")

stopifnot(all(between(lf_2011$lf_lang_2011, 0, 1), na.rm = TRUE))
stopifnot(all(between(lf_2011$lf_mt_2011,   0, 1), na.rm = TRUE))

prop_check_2011 <- c16 %>%
  filter(!is.na(mt_c), mt_c %% 1000 == 0) %>%
  group_by(`area name`) %>%
  summarise(prop_sum = sum(proportion, na.rm = TRUE), .groups = "drop") %>%
  filter(abs(prop_sum - 1) > 0.01)
stopifnot(nrow(prop_check_2011) == 0)

state_codes_2011 <- c16 %>%
  distinct(`area name`, `state code`)


# =============================================================================
# 4. CENSUS 2001: LINGUISTIC FRACTIONALIZATION
# =============================================================================

c16_2001_files <- list.files(PATH_C16_2001, pattern = "\\.(xls|xlsx)$",
                              full.names = TRUE)

safe_clean <- purrr::safely(clean_c16_2001_file)
res         <- purrr::map(c16_2001_files, safe_clean)

failed <- res %>% purrr::map("error") %>% rlang::set_names(basename(c16_2001_files))
failed[!vapply(failed, is.null, logical(1))]

c16_2001 <- res %>% purrr::map("result") %>% purrr::compact() %>% dplyr::bind_rows()

c16_2001 <- c16_2001 %>%
  mutate(
    `area name`        = clean_area_name(`area name`),
    mt                 = str_squish(str_remove_all(`mother tongue name`, "\\d+")),
    mt_c               = as.integer(`mother tongue code`),
    `total population` = as.numeric(as.character(`total population`))
  )

c16_2001 <- c16_2001 %>%
  mutate(
    language_code_bucket = ifelse(
      !is.na(mt_c) & mt_c >= 1000,
      (mt_c %/% 1000) * 1000,
      NA_integer_
    )
  )

lang_lookup_2001 <- c16_2001 %>%
  filter(!is.na(mt_c), mt_c %% 1000 == 0) %>%
  count(mt_c, mt, name = "n", sort = TRUE) %>%
  group_by(mt_c) %>%
  slice_max(n, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(language_code_bucket = mt_c, language_name = mt)

c16_2001 <- c16_2001 %>%
  left_join(lang_lookup_2001, by = "language_code_bucket") %>%
  mutate(
    mt = if_else(
      !is.na(mt_c) & mt_c %% 1000 == 0 & !str_detect(mt, "_total$"),
      paste0(mt, "_total"), mt
    ),
    language_name = if_else(
      !is.na(language_name) & mt_c %% 1000 == 0 & !str_detect(language_name, "_total$"),
      paste0(language_name, "_total"), language_name
    )
  )

state_pop_2001 <- c16_2001 %>%
  filter(!is.na(mt_c), mt_c %% 1000 == 0) %>%
  group_by(`area name`) %>%
  summarise(state_pop = sum(`total population`, na.rm = TRUE), .groups = "drop")

c16_2001 <- c16_2001 %>%
  left_join(state_pop_2001, by = "area name") %>%
  group_by(`area name`) %>%
  mutate(proportion = `total population` / state_pop) %>%
  ungroup() %>%
  mutate(prop_squared = proportion^2) %>%
  select(-`mother tongue name`, -`mother tongue code`)

lf_lang_2001 <- c16_2001 %>%
  filter(!is.na(mt_c), mt_c %% 1000 == 0) %>%
  group_by(`area name`) %>%
  summarise(lf_lang_2001 = 1 - sum(prop_squared, na.rm = TRUE), .groups = "drop")

lf_mt_2001 <- c16_2001 %>%
  filter(!is.na(mt_c), mt_c %% 1000 != 0) %>%
  group_by(`area name`) %>%
  summarise(lf_mt_2001 = 1 - sum(prop_squared, na.rm = TRUE), .groups = "drop")

lf_2001 <- left_join(lf_lang_2001, lf_mt_2001, by = "area name")

stopifnot(all(between(lf_2001$lf_lang_2001, 0, 1), na.rm = TRUE))
stopifnot(all(between(lf_2001$lf_mt_2001,   0, 1), na.rm = TRUE))

prop_check_2001 <- c16_2001 %>%
  filter(!is.na(mt_c), mt_c %% 1000 == 0) %>%
  group_by(`area name`) %>%
  summarise(prop_sum = sum(proportion, na.rm = TRUE), .groups = "drop") %>%
  filter(abs(prop_sum - 1) > 0.01)
stopifnot(nrow(prop_check_2001) == 0)

rm(res, failed, lang_lookup, lang_lookup_2001, state_pop_2001, state_pop_2011)


# =============================================================================
# 5. COMBINE LF INDICES AND BUILD STATIC FRACTIONALIZATION TABLE
# =============================================================================

lf <- full_join(lf_2001, lf_2011, by = "area name") %>%
  mutate(
    mt_diff   = lf_mt_2011   - lf_mt_2001,
    lang_diff = lf_lang_2011 - lf_lang_2001
  )

lf_static <- lf %>%
  transmute(
    `area name`,
    lf_lang_2001, lf_mt_2001,
    lf_lang_2011, lf_mt_2011,
    mt_diff, lang_diff
  ) %>%
  distinct(`area name`, .keep_all = TRUE)

stopifnot(nrow(lf_static) == n_distinct(lf_static$`area name`))


# =============================================================================
# 6. GDP / NSDP PANEL (2004-2024, CONSTANT PRICES)
# =============================================================================

full_nsdp <- read_excel(PATH_NSDP, sheet = 5)
full_nsdp <- full_nsdp[-c(1:3), ]
colnames(full_nsdp)    <- full_nsdp[1, ]
full_nsdp              <- full_nsdp[-1, ]
colnames(full_nsdp)[1] <- "area name"

full_nsdp <- full_nsdp %>%
  mutate(`area name` = clean_area_name(`area name`))

gdp_long <- full_nsdp %>%
  pivot_longer(
    cols      = matches("^\\d{4}-\\d{2}$"),
    names_to  = "year_raw",
    values_to = "nsdp"
  ) %>%
  mutate(
    year = as.integer(substr(year_raw, 1, 4)),
    nsdp = parse_number(as.character(nsdp))
  ) %>%
  arrange(`area name`, year)

panel_df <- gdp_long %>%
  left_join(lf_static,        by = "area name") %>%
  left_join(state_codes_2011, by = "area name")

unmatched_gdp <- anti_join(gdp_long, lf_static, by = "area name") %>%
  distinct(`area name`)
if (nrow(unmatched_gdp) > 0) message("GDP states without LF match: ", paste(unmatched_gdp$`area name`, collapse = ", "))

panel_df <- panel(panel_df, ~`area name` + year)

panel_df <- panel_df %>%
  mutate(
    g_log       = log(nsdp) - log(l(nsdp, 1)),
    log_gdp_lag = log(l(nsdp, 1))
  )

stopifnot(all(panel_df %>% count(`area name`, year) %>% pull(n) == 1))


# =============================================================================
# 7. RELIGIOUS FRACTIONALIZATION (CENSUS 2011)
# =============================================================================

religion_2011 <- read_excel(PATH_RELIGION, sheet = 1)

colnames(religion_2011)[colnames(religion_2011) == "...6"]  <- "area name"
colnames(religion_2011)[colnames(religion_2011) == "C -1 POPULATION BY RELIGIOUS COMMUNITY - 2011"] <- "total population"
colnames(religion_2011)[colnames(religion_2011) == "...11"] <- "hindu"
colnames(religion_2011)[colnames(religion_2011) == "...14"] <- "muslim"
colnames(religion_2011)[colnames(religion_2011) == "...17"] <- "christian"
colnames(religion_2011)[20] <- "sikh"
colnames(religion_2011)[23] <- "buddhist"
colnames(religion_2011)[26] <- "jain"
colnames(religion_2011)[29] <- "other religions"
colnames(religion_2011)[32] <- "no_answer"

religion_2011 <- religion_2011[religion_2011$...7 == "Total", ]
religion_2011 <- religion_2011[, c(2, 6, 8, 11, 14, 17, 20, 23, 26, 29, 32)]
religion_2011 <- religion_2011[-c(1:3), ]

religion_2011 <- religion_2011 %>%
  mutate(
    `area name` = clean_area_name(`area name`),
    across(c(hindu, muslim, christian, sikh, buddhist, jain, `other religions`, no_answer),
           as.numeric)
  )

religion_static <- religion_2011 %>%
  mutate(across(
    c(hindu, muslim, christian, sikh, buddhist, jain, `other religions`, no_answer),
    ~ (.x / `total population`)^2,
    .names = "prop_sq_{.col}"
  )) %>%
  mutate(rf = 1 - rowSums(across(starts_with("prop_sq_")), na.rm = TRUE)) %>%
  select(`area name`, rf) %>%
  distinct(`area name`, .keep_all = TRUE)

stopifnot(nrow(religion_static) == n_distinct(religion_static$`area name`))

panel_df <- panel_df %>%
  left_join(religion_static, by = "area name")


# =============================================================================
# 8. DEMOGRAPHIC CONTROLS (CENSUS 2011)
# =============================================================================

# --- 8a. Age structure ---

age_2011 <- read_excel(PATH_AGE, sheet = 1)
age_2011 <- age_2011[-c(1:3), ]

age_clean <- age_2011 %>%
  filter(age != "Age not stated", age != "100+") %>%
  mutate(
    state_code = readr::parse_number(as.character(`state code`)),
    age_num    = suppressWarnings(as.integer(age)),
    Persons    = readr::parse_number(as.character(Persons))
  ) %>%
  filter(!is.na(state_code), !is.na(age_num))

panel_df <- panel_df %>%
  mutate(state_code = as.integer(`state code`))

school_age_share <- age_clean %>%
  group_by(state_code) %>%
  summarise(
    total_pop_2011    = sum(Persons, na.rm = TRUE),
    pop_6_18_2011     = sum(Persons[age_num >= 6 & age_num <= 18], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(school_age_share_2011 = pop_6_18_2011 / total_pop_2011) %>%
  select(state_code, school_age_share_2011)

elderly_share <- age_clean %>%
  group_by(state_code) %>%
  summarise(
    total_pop_2011  = sum(Persons, na.rm = TRUE),
    pop_60plus_2011 = sum(Persons[age_num >= 60], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(elderly_share_2011 = pop_60plus_2011 / total_pop_2011) %>%
  select(state_code, elderly_share_2011)

total_pop <- age_clean %>%
  group_by(state_code) %>%
  summarise(total_pop_2011 = sum(Persons, na.rm = TRUE), .groups = "drop")

panel_df <- panel_df %>%
  left_join(school_age_share, by = "state_code") %>%
  left_join(elderly_share,    by = "state_code") %>%
  left_join(total_pop,        by = "state_code") %>%
  mutate(log_pop_2011 = log(total_pop_2011))

# --- 8b. Urbanization (Primary Census Abstract 2011) ---

pca_2011 <- read_excel(PATH_PCA, sheet = 1)
pca_2011 <- pca_2011[, c(1, 7, 8, 9, 11)]
pca_2011 <- pca_2011[pca_2011$Level == "STATE", -2]

urban_static <- pca_2011 %>%
  pivot_wider(names_from = TRU, values_from = TOT_P) %>%
  rename(State_Name = Name, Total_Pop = Total, Urban_Pop = Urban) %>%
  mutate(
    `area name`       = clean_area_name(State_Name),
    Total_Pop         = readr::parse_number(as.character(Total_Pop)),
    Urban_Pop         = readr::parse_number(as.character(Urban_Pop)),
    urban_share_2011  = Urban_Pop / Total_Pop
  ) %>%
  select(`area name`, urban_share_2011) %>%
  distinct(`area name`, .keep_all = TRUE)

stopifnot(nrow(urban_static) == n_distinct(urban_static$`area name`))

panel_df <- panel_df %>%
  left_join(urban_static, by = "area name")

# --- 8c. Coastal access (binary) ---

coastal_states <- c(
  "andhra pradesh", "goa", "gujarat", "karnataka", "kerala",
  "maharashtra", "odisha", "tamil nadu", "west bengal",
  "andaman & nicobar islands", "puducherry"
)

panel_df <- panel_df %>%
  mutate(coastal = as.integer(`area name` %in% coastal_states))


# =============================================================================
# 9. PUBLIC SPENDING DATA
# =============================================================================

# --- 9a. Education expenditure (% of GSDP) ---

educ <- read_excel(PATH_NSDP, sheet = 8)
colnames(educ)[1] <- "area name"

educ_long <- educ %>%
  mutate(`area name` = clean_area_name(`area name`)) %>%
  pivot_longer(
    cols      = -`area name`,
    names_to  = "year_raw",
    values_to = "edu_gdp_share"
  ) %>%
  mutate(
    year          = as.integer(substr(year_raw, 1, 4)),
    edu_gdp_share = as.numeric(edu_gdp_share)
  ) %>%
  select(`area name`, year, edu_gdp_share)

panel_df <- panel_df %>%
  left_join(educ_long, by = c("area name", "year"))

# --- 9b. Government Health Expenditure (% of GSDP), NHA 2014-2020 ---

nha_raw <- list(
  "2019-20" = read_csv(file.path(PATH_NHA, "2019-20.csv")),
  "2018-19" = read_csv(file.path(PATH_NHA, "NHA 2018-19_.csv")),
  "2017-18" = read_csv(file.path(PATH_NHA, "2017-18.csv")),
  "2016-17" = read_csv(file.path(PATH_NHA, "tabula-2016-17.csv")),
  "2015-16" = read_csv(file.path(PATH_NHA, "tabula--2015-16.csv")),
  "2014-15" = read_csv(file.path(PATH_NHA, "tabula-14-15.csv"))
)

nha_raw[["2019-20"]] <- nha_raw[["2019-20"]][-c(1:4, 7, 16, 18, 19), -1]
nha_raw[["2018-19"]] <- nha_raw[["2018-19"]][-c(1, 2, 5, 14, 16, 28, 29, 38), -1]
nha_raw[["2017-18"]] <- nha_raw[["2017-18"]][-c(1, 2), -1]
nha_raw[["2016-17"]] <- nha_raw[["2016-17"]][-c(1, 2), -c(1, 3:7)]
nha_raw[["2015-16"]] <- nha_raw[["2015-16"]][-1, c(2, 9)]
nha_raw[["2014-15"]] <- nha_raw[["2014-15"]][-1, c(2, 9)]

nha_panel <- imap(nha_raw, function(df, yr) {
  df          <- as.data.frame(df)
  names(df)[1:2] <- c("area name", "ghe_gsdp")
  df$year_raw <- yr
  df$ghe_gsdp <- parse_number(as.character(df$ghe_gsdp))
  df
}) %>%
  bind_rows() %>%
  mutate(
    `area name` = clean_area_name(`area name`),
    year        = as.integer(substr(year_raw, 1, 4))
  ) %>%
  select(`area name`, year, ghe_gsdp) %>%
  group_by(`area name`, year) %>%
  summarise(ghe_gsdp = mean(ghe_gsdp, na.rm = TRUE), .groups = "drop")

panel_df <- panel_df %>%
  left_join(nha_panel, by = c("area name", "year"))

# Save checkpoint
saveRDS(panel_df, file.path(DATA_ROOT, "panel_clean.rds"))


# =============================================================================
# 10. SUMMARY STATISTICS
# =============================================================================

summary_vars <- panel_df %>%
  filter(year >= 2011, year <= 2019) %>%
  select(
    ghe_gsdp, edu_gdp_share, lf_lang_2011, rf,
    log_gdp_lag, urban_share_2011, elderly_share_2011,
    school_age_share_2011, g_log
  )

var_labels <- c(
  ghe_gsdp              = "Health expenditure (% of GSDP)",
  edu_gdp_share         = "Education expenditure (% of GSDP)",
  lf_lang_2011          = "Language fractionalization (2011)",
  rf                    = "Religious fractionalization (2011)",
  log_gdp_lag           = "Log GSDP per capita (lagged)",
  urban_share_2011      = "Urban population share (2011)",
  elderly_share_2011    = "Elderly population share (60+, 2011)",
  school_age_share_2011 = "School-age population share (6-18, 2011)",
  g_log                 = "Log real per capita GSDP growth"
)

summary_tbl <- summary_vars %>%
  summarise(across(
    everything(),
    list(N = ~ sum(!is.na(.)), Mean = ~ mean(., na.rm = TRUE),
         SD = ~ sd(., na.rm = TRUE), Min = ~ min(., na.rm = TRUE),
         Max = ~ max(., na.rm = TRUE)),
    .names = "{.col}_{.fn}"
  )) %>%
  pivot_longer(everything(), names_to = c("variable", "stat"),
               names_sep = "_(?=[^_]+$)") %>%
  pivot_wider(names_from = stat, values_from = value) %>%
  mutate(Variable = var_labels[variable]) %>%
  select(Variable, N, Mean, SD, Min, Max)

tab_summary <- summary_tbl %>%
  gt() %>%
  tab_header(title    = "Summary Statistics",
             subtitle = "Indian states, 2011-2019") %>%
  fmt_number(columns = c(Mean, SD, Min, Max), decimals = 3) %>%
  cols_align(align = "center", columns = c(N, Mean, SD, Min, Max)) %>%
  tab_source_note(source_note = md(
    "**Notes:** Health and education expenditure are a share of GSDP. \
     Fractionalization indices computed from Census of India 2011. \
     Sample: Indian states observed annually 2011-2019."
  ))

gt::gtsave(tab_summary, file.path(RESULTS_DIR, "summary-statistics.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)


# =============================================================================
# 11. MISSINGNESS DIAGNOSTICS (HEALTH PANEL)
# =============================================================================

health_panel <- panel_df %>%
  filter(year >= 2014, year <= 2019) %>%
  left_join(gdp_long, by = c("area name", "year"))

health_panel <- health_panel %>%
  filter(!`area name` %in% c("telangana", "manipur"))

miss_logit_gdp <- glm(is.na(ghe_gsdp) ~ log_gdp_lag,  family = binomial, data = health_panel)
miss_logit_lf  <- glm(is.na(ghe_gsdp) ~ lf_lang_2011, family = binomial, data = health_panel)

miss_logit_tbl <- tibble(
  Predictor   = c("Log GSDP per capita (lagged)", "Language fractionalization (2011)"),
  Coefficient = c(coef(miss_logit_gdp)["log_gdp_lag"],
                  coef(miss_logit_lf)["lf_lang_2011"]),
  `Std. Error` = c(summary(miss_logit_gdp)$coefficients["log_gdp_lag",    "Std. Error"],
                   summary(miss_logit_lf)$coefficients["lf_lang_2011", "Std. Error"]),
  `p-value`   = c(summary(miss_logit_gdp)$coefficients["log_gdp_lag",    "Pr(>|z|)"],
                  summary(miss_logit_lf)$coefficients["lf_lang_2011", "Pr(>|z|)"])
) %>%
  mutate(across(where(is.numeric), ~ round(.x, 4)))

miss_by_year <- health_panel %>%
  group_by(year) %>%
  summarise(N = n(), missing_share = round(mean(is.na(ghe_gsdp)), 2), .groups = "drop")

print(miss_logit_tbl)
print(miss_by_year)


# =============================================================================
# 12. REGRESSIONS: FRACTIONALIZATION AND ECONOMIC GROWTH
# =============================================================================

growth_df <- panel_df %>% filter(!is.na(g_log))

setFixest_se(type = "cluster", cluster = ~`area name`)

# Table 1: Language fractionalization -> growth
m1 <- feols(g_log ~ lf_lang_2011,                                                           data = growth_df)
m2 <- feols(g_log ~ lf_lang_2011                                                  | year,   data = growth_df)
m3 <- feols(g_log ~ lf_lang_2011 + log_gdp_lag                                   | year,   data = growth_df)
m4 <- feols(g_log ~ lf_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year,   data = growth_df)

tab1 <- modelsummary(
  list("(1) LF only" = m1, "(2) + Year FE" = m2,
       "(3) + Lag log GDP" = m3, "(4) + Controls" = m4),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit  = "AIC|BIC|Log.Lik|RMSE",
  title     = "Table 1: Language fractionalization and growth",
  output    = "gt"
)
gt::gtsave(tab1, file.path(RESULTS_DIR, "table-1.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

# Table 2: Mother tongue fractionalization -> growth
m5 <- feols(g_log ~ lf_mt_2011,                                                              data = growth_df)
m6 <- feols(g_log ~ lf_mt_2011                                                   | year,     data = growth_df)
m7 <- feols(g_log ~ lf_mt_2011 + log_gdp_lag                                     | year,     data = growth_df)
m8 <- feols(g_log ~ lf_mt_2011 + log_gdp_lag + rf + coastal + urban_share_2011   | year,     data = growth_df)

tab2 <- modelsummary(
  list("(1) MTF only" = m5, "(2) + Year FE" = m6,
       "(3) + Lag log GDP" = m7, "(4) + Controls" = m8),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit  = "AIC|BIC|Log.Lik|RMSE",
  title     = "Table 2: Mother tongue fractionalization and growth",
  output    = "gt"
)
gt::gtsave(tab2, file.path(RESULTS_DIR, "table-2.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)


# =============================================================================
# 13. REGRESSIONS: FRACTIONALIZATION AND EDUCATION SPENDING
# =============================================================================

edu_panel <- panel_df %>% filter(year <= 2019, !is.na(edu_gdp_share))

# Table 3: Language fractionalization -> education spending
e1 <- feols(edu_gdp_share ~ lf_lang_2011,                                                                        data = edu_panel)
e2 <- feols(edu_gdp_share ~ lf_lang_2011                                                              | year,    data = edu_panel)
e3 <- feols(edu_gdp_share ~ lf_lang_2011 + log_gdp_lag                                                | year,    data = edu_panel)
e4 <- feols(edu_gdp_share ~ lf_lang_2011 + log_gdp_lag + rf + school_age_share_2011 + urban_share_2011 | year,   data = edu_panel)

tab3 <- modelsummary(
  list("(1) LF only" = e1, "(2) + Year FE" = e2,
       "(3) + Lag log GDP" = e3, "(4) + Controls" = e4),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit  = "AIC|BIC|Log.Lik|RMSE",
  title     = "Table 3: Language fractionalization and education spending",
  output    = "gt"
)
gt::gtsave(tab3, file.path(RESULTS_DIR, "table-3.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

# Table 4: Mother tongue fractionalization -> education spending
e5 <- feols(edu_gdp_share ~ lf_mt_2011,                                                                          data = edu_panel)
e6 <- feols(edu_gdp_share ~ lf_mt_2011                                                                | year,    data = edu_panel)
e7 <- feols(edu_gdp_share ~ lf_mt_2011 + log_gdp_lag                                                  | year,    data = edu_panel)
e8 <- feols(edu_gdp_share ~ lf_mt_2011 + log_gdp_lag + rf + school_age_share_2011 + urban_share_2011  | year,    data = edu_panel)

tab4 <- modelsummary(
  list("(1) MTF only" = e5, "(2) + Year FE" = e6,
       "(3) + Lag log GDP" = e7, "(4) + Controls" = e8),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit  = "AIC|BIC|Log.Lik|RMSE",
  title     = "Table 4: Mother tongue fractionalization and education spending",
  output    = "gt"
)
gt::gtsave(tab4, file.path(RESULTS_DIR, "table-4.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

# --- Coefficient plot: LF effect on education spending across specifications ---

lf_edu_coefs <- bind_rows(
  lapply(
    list("(1) LF only"       = e1, "(2) + Year FE"    = e2,
         "(3) + Lag log GDP" = e3, "(4) + Controls"   = e4),
    function(m) {
      ci <- confint(m)["lf_lang_2011", ]
      data.frame(estimate  = coef(m)["lf_lang_2011"],
                 conf_low  = ci[[1]],
                 conf_high = ci[[2]])
    }
  ), .id = "model"
) %>%
  mutate(model = factor(model, levels = c("(1) LF only", "(2) + Year FE",
                                          "(3) + Lag log GDP", "(4) + Controls")))

coef_plot <- ggplot(lf_edu_coefs,
                    aes(x = model, y = estimate, ymin = conf_low, ymax = conf_high)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_pointrange(size = 0.8) +
  labs(
    title    = "Effect of Linguistic Fractionalization on Education Spending",
    subtitle = "Coefficient on language fractionalization index (95% CI, state-clustered)",
    x        = NULL,
    y        = "Coefficient estimate",
    caption  = "Dependent variable: education expenditure as % of GSDP. Indian states, 2011-2019."
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.x = element_blank(),
        plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

ggsave(file.path(RESULTS_DIR, "coef-lf-education.png"), coef_plot,
       width = 8, height = 5, dpi = 300)


# =============================================================================
# 14. REGRESSIONS: FRACTIONALIZATION AND HEALTHCARE SPENDING
# =============================================================================

health_reg_panel <- panel_df %>%
  filter(year >= 2014, year <= 2019, !is.na(ghe_gsdp)) %>%
  filter(!`area name` %in% c("telangana", "manipur"))

# Table 5: Language fractionalization -> health spending
h1 <- feols(ghe_gsdp ~ lf_lang_2011,                                                                              data = health_reg_panel)
h2 <- feols(ghe_gsdp ~ lf_lang_2011 + log_gdp_lag,                                                                data = health_reg_panel)
h3 <- feols(ghe_gsdp ~ lf_lang_2011 + log_gdp_lag                                                     | year,     data = health_reg_panel)
h4 <- feols(ghe_gsdp ~ lf_lang_2011 + log_gdp_lag + rf + urban_share_2011 + elderly_share_2011        | year,     data = health_reg_panel)

tab5 <- modelsummary(
  list("(1) LF only" = h1, "(2) + Lag GDP" = h2,
       "(3) + Year FE" = h3, "(4) + Controls" = h4),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit  = "AIC|BIC|Log.Lik|RMSE",
  title     = "Table 5: Language fractionalization and healthcare spending",
  output    = "gt"
)
gt::gtsave(tab5, file.path(RESULTS_DIR, "table-5.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

# Table 6: Mother tongue fractionalization -> health spending
h5 <- feols(ghe_gsdp ~ lf_mt_2011,                                                                                data = health_reg_panel)
h6 <- feols(ghe_gsdp ~ lf_mt_2011 + log_gdp_lag,                                                                  data = health_reg_panel)
h7 <- feols(ghe_gsdp ~ lf_mt_2011 + log_gdp_lag                                                        | year,    data = health_reg_panel)
h8 <- feols(ghe_gsdp ~ lf_mt_2011 + log_gdp_lag + rf + urban_share_2011 + elderly_share_2011           | year,    data = health_reg_panel)

tab6 <- modelsummary(
  list("(1) MTF only" = h5, "(2) + Lag GDP" = h6,
       "(3) + Year FE" = h7, "(4) + Controls" = h8),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit  = "AIC|BIC|Log.Lik|RMSE",
  title     = "Table 6: Mother tongue fractionalization and healthcare spending",
  output    = "gt"
)
gt::gtsave(tab6, file.path(RESULTS_DIR, "table-6.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)


# =============================================================================
# 15. AUXILIARY: SPENDING -> GROWTH REGRESSIONS
# =============================================================================

# --- Education -> growth ---
edu_growth_df <- panel_df %>%
  filter(year >= 2012, year <= 2019) %>%
  arrange(`area name`, year) %>%
  group_by(`area name`) %>%
  mutate(edu_share_l1 = lag(edu_gdp_share, 1)) %>%
  ungroup() %>%
  filter(!is.na(g_log), !is.na(edu_share_l1))

eg1 <- feols(g_log ~ edu_share_l1 + log_gdp_lag | year,               data = edu_growth_df)
eg2 <- feols(g_log ~ edu_share_l1 + log_gdp_lag | year + `area name`, data = edu_growth_df)

tab_eg <- modelsummary(
  list("(1) + Year FE" = eg1, "(2) + State & Year FE" = eg2),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit  = "AIC|BIC|Log.Lik|RMSE",
  title     = "Does education spending predict growth? (1-year lag)",
  output    = "gt"
)
gt::gtsave(tab_eg, file.path(RESULTS_DIR, "edu-to-growth.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

# --- Healthcare -> growth ---
health_growth_df <- panel_df %>%
  filter(year >= 2014, year <= 2019) %>%
  arrange(`area name`, year) %>%
  group_by(`area name`) %>%
  mutate(ghe_gsdp_l1 = lag(ghe_gsdp, 1)) %>%
  ungroup() %>%
  filter(!is.na(g_log), !is.na(ghe_gsdp_l1))

hg1 <- feols(g_log ~ ghe_gsdp_l1 + log_gdp_lag | year,               data = health_growth_df)
hg2 <- feols(g_log ~ ghe_gsdp_l1 + log_gdp_lag | year + `area name`, data = health_growth_df)

tab_hg <- modelsummary(
  list("(1) + Year FE" = hg1, "(2) + State & Year FE" = hg2),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit  = "AIC|BIC|Log.Lik|RMSE",
  title     = "Does healthcare spending predict growth? (1-year lag)",
  output    = "gt"
)
gt::gtsave(tab_hg, file.path(RESULTS_DIR, "health-to-growth.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)


# =============================================================================
# 16. ROBUSTNESS CHECKS
# =============================================================================

# Refresh analysis subsets
growth_df <- panel_df %>% filter(!is.na(g_log))
edu_panel <- panel_df %>% filter(year <= 2019, !is.na(edu_gdp_share))


# -----------------------------------------------------------------------------
# TEST A: Drop influential outliers (Delhi, Goa)
# Delhi (99% urban, capital city effects) and Goa (extreme growth volatility)
# are plausible drivers of null growth results. Stable coefficients across
# all columns indicate the finding is robust to their exclusion.
# -----------------------------------------------------------------------------

growth_no_delhi <- growth_df %>% filter(`area name` != "nct of delhi")
growth_no_goa   <- growth_df %>% filter(`area name` != "goa")
growth_no_both  <- growth_df %>% filter(!`area name` %in% c("nct of delhi", "goa"))

edu_no_delhi <- edu_panel %>% filter(`area name` != "nct of delhi")
edu_no_goa   <- edu_panel %>% filter(`area name` != "goa")
edu_no_both  <- edu_panel %>% filter(!`area name` %in% c("nct of delhi", "goa"))

rob_A_g_base     <- feols(g_log ~ lf_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_df)
rob_A_g_no_delhi <- feols(g_log ~ lf_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_no_delhi)
rob_A_g_no_goa   <- feols(g_log ~ lf_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_no_goa)
rob_A_g_no_both  <- feols(g_log ~ lf_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_no_both)

tab_A_growth <- modelsummary(
  list("Full sample" = rob_A_g_base, "Drop Delhi" = rob_A_g_no_delhi,
       "Drop Goa" = rob_A_g_no_goa, "Drop Delhi & Goa" = rob_A_g_no_both),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit = "AIC|BIC|Log.Lik|RMSE",
  title = "Robustness A: Growth — Excluding Influential States",
  notes = "Dependent variable: log per capita GSDP growth. Standard errors clustered by state.",
  output = "gt"
)
gt::gtsave(tab_A_growth, file.path(RESULTS_DIR, "robustness-A-growth-outliers.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

rob_A_e_base     <- feols(edu_gdp_share ~ lf_lang_2011 + rf + school_age_share_2011 + urban_share_2011 + log_gdp_lag | year, data = edu_panel)
rob_A_e_no_delhi <- feols(edu_gdp_share ~ lf_lang_2011 + rf + school_age_share_2011 + urban_share_2011 + log_gdp_lag | year, data = edu_no_delhi)
rob_A_e_no_goa   <- feols(edu_gdp_share ~ lf_lang_2011 + rf + school_age_share_2011 + urban_share_2011 + log_gdp_lag | year, data = edu_no_goa)
rob_A_e_no_both  <- feols(edu_gdp_share ~ lf_lang_2011 + rf + school_age_share_2011 + urban_share_2011 + log_gdp_lag | year, data = edu_no_both)

tab_A_edu <- modelsummary(
  list("Full sample" = rob_A_e_base, "Drop Delhi" = rob_A_e_no_delhi,
       "Drop Goa" = rob_A_e_no_goa, "Drop Delhi & Goa" = rob_A_e_no_both),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit = "AIC|BIC|Log.Lik|RMSE",
  title = "Robustness A: Education — Excluding Influential States",
  notes = "Dependent variable: education spending as % of GSDP. Standard errors clustered by state.",
  output = "gt"
)
gt::gtsave(tab_A_edu, file.path(RESULTS_DIR, "robustness-A-edu-outliers.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

cat("✓ Test A complete: outlier exclusion tables saved\n")


# -----------------------------------------------------------------------------
# TEST B: Pre-determined (2001) fractionalization
# 2001 fractionalization cannot be caused by 2011-2019 economic outcomes,
# partially addressing reverse causality.
# -----------------------------------------------------------------------------

stopifnot("lf_lang_2001" %in% colnames(panel_df))

growth_df <- panel_df %>% filter(!is.na(g_log))
edu_panel <- panel_df %>% filter(year <= 2019, !is.na(edu_gdp_share))

rob_B_g_2011 <- feols(g_log ~ lf_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_df)
rob_B_g_2001 <- feols(g_log ~ lf_lang_2001 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_df)
rob_B_g_mt   <- feols(g_log ~ lf_mt_2001   + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_df)

tab_B_growth <- modelsummary(
  list("2011 LF (baseline)" = rob_B_g_2011,
       "2001 LF"            = rob_B_g_2001,
       "2001 MTF"           = rob_B_g_mt),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit = "AIC|BIC|Log.Lik|RMSE",
  title = "Robustness B: Growth — Pre-determined (2001) Fractionalization",
  notes = "2001 census fractionalization is pre-determined relative to 2011-2019 outcomes. All specifications include year FE and the full control set.",
  output = "gt"
)
gt::gtsave(tab_B_growth, file.path(RESULTS_DIR, "robustness-B-growth-2001LF.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

rob_B_e_2011 <- feols(edu_gdp_share ~ lf_lang_2011 + rf + school_age_share_2011 + urban_share_2011 + log_gdp_lag | year, data = edu_panel)
rob_B_e_2001 <- feols(edu_gdp_share ~ lf_lang_2001 + rf + school_age_share_2011 + urban_share_2011 + log_gdp_lag | year, data = edu_panel)
rob_B_e_mt   <- feols(edu_gdp_share ~ lf_mt_2001   + rf + school_age_share_2011 + urban_share_2011 + log_gdp_lag | year, data = edu_panel)

tab_B_edu <- modelsummary(
  list("2011 LF (baseline)" = rob_B_e_2011,
       "2001 LF"            = rob_B_e_2001,
       "2001 MTF"           = rob_B_e_mt),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit = "AIC|BIC|Log.Lik|RMSE",
  title = "Robustness B: Education — Pre-determined (2001) Fractionalization",
  notes = "2001 census fractionalization is pre-determined relative to 2011-2019 outcomes. All specifications include year FE and the full control set.",
  output = "gt"
)
gt::gtsave(tab_B_edu, file.path(RESULTS_DIR, "robustness-B-edu-2001LF.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

cat("✓ Test B complete: 2001 fractionalization tables saved\n")


# -----------------------------------------------------------------------------
# TEST C: Montalvo-Reynal-Querol (MRQ) polarization index
# Fractionalization: probability two random people speak different languages.
# Polarization: whether society splits into two large opposing groups.
# MRQ formula: POL = 4 * sum(pi^2 * (1 - pi))
# -----------------------------------------------------------------------------

stopifnot(exists("c16"))

pol_lang_2011 <- c16 %>%
  filter(!is.na(mt_c), mt_c %% 1000 == 0) %>%
  group_by(`area name`) %>%
  summarise(pol_lang_2011 = 4 * sum(proportion^2 * (1 - proportion), na.rm = TRUE),
            .groups = "drop")

pol_mt_2011 <- c16 %>%
  filter(!is.na(mt_c), mt_c %% 1000 != 0) %>%
  group_by(`area name`) %>%
  summarise(pol_mt_2011 = 4 * sum(proportion^2 * (1 - proportion), na.rm = TRUE),
            .groups = "drop")

panel_df <- panel_df %>%
  left_join(pol_lang_2011, by = "area name") %>%
  left_join(pol_mt_2011,   by = "area name")

growth_df <- panel_df %>% filter(!is.na(g_log))
edu_panel <- panel_df %>% filter(year <= 2019, !is.na(edu_gdp_share))

rob_C_g_frac <- feols(g_log ~ lf_lang_2011  + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_df)
rob_C_g_pol  <- feols(g_log ~ pol_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_df)
rob_C_g_both <- feols(g_log ~ lf_lang_2011 + pol_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_df)

tab_C_growth <- modelsummary(
  list("Fractionalization" = rob_C_g_frac,
       "Polarization (MRQ)" = rob_C_g_pol,
       "Both" = rob_C_g_both),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit = "AIC|BIC|Log.Lik|RMSE",
  title = "Robustness C: Growth — Fractionalization vs. Polarization (MRQ 2005)",
  notes = "Polarization: POL = 4 * sum(pi^2 * (1-pi)), Montalvo & Reynal-Querol (2005). Both from 2011 Census.",
  output = "gt"
)
gt::gtsave(tab_C_growth, file.path(RESULTS_DIR, "robustness-C-growth-polarization.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

rob_C_e_frac <- feols(edu_gdp_share ~ lf_lang_2011  + rf + school_age_share_2011 + urban_share_2011 + log_gdp_lag | year, data = edu_panel)
rob_C_e_pol  <- feols(edu_gdp_share ~ pol_lang_2011 + rf + school_age_share_2011 + urban_share_2011 + log_gdp_lag | year, data = edu_panel)
rob_C_e_both <- feols(edu_gdp_share ~ lf_lang_2011 + pol_lang_2011 + rf + school_age_share_2011 + urban_share_2011 + log_gdp_lag | year, data = edu_panel)

tab_C_edu <- modelsummary(
  list("Fractionalization" = rob_C_e_frac,
       "Polarization (MRQ)" = rob_C_e_pol,
       "Both" = rob_C_e_both),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit = "AIC|BIC|Log.Lik|RMSE",
  title = "Robustness C: Education — Fractionalization vs. Polarization (MRQ 2005)",
  notes = "Polarization: POL = 4 * sum(pi^2 * (1-pi)), Montalvo & Reynal-Querol (2005).",
  output = "gt"
)
gt::gtsave(tab_C_edu, file.path(RESULTS_DIR, "robustness-C-edu-polarization.png"),
           vwidth = 2200, vheight = 1400, zoom = 2)

cat("✓ Test C complete: polarization tables saved\n")


# -----------------------------------------------------------------------------
# TEST D: Heterogeneous effects by state capacity
# Tests whether the diversity-spending relationship varies with development.
# Lagged log GDP per capita proxies state capacity.
# -----------------------------------------------------------------------------

growth_df <- growth_df %>%
  mutate(
    gdp_lag_c = log_gdp_lag - mean(log_gdp_lag, na.rm = TRUE),
    high_cap  = as.integer(log_gdp_lag > median(log_gdp_lag, na.rm = TRUE))
  )

edu_panel <- edu_panel %>%
  mutate(
    gdp_lag_c = log_gdp_lag - mean(log_gdp_lag, na.rm = TRUE),
    high_cap  = as.integer(log_gdp_lag > median(log_gdp_lag, na.rm = TRUE))
  )

rob_D_g_base  <- feols(g_log ~ lf_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_df)
rob_D_g_inter <- feols(g_log ~ lf_lang_2011 * gdp_lag_c   + rf + coastal + urban_share_2011 | year, data = growth_df)
rob_D_g_low   <- feols(g_log ~ lf_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_df %>% filter(high_cap == 0))
rob_D_g_high  <- feols(g_log ~ lf_lang_2011 + log_gdp_lag + rf + coastal + urban_share_2011 | year, data = growth_df %>% filter(high_cap == 1))

tab_D_growth <- modelsummary(
  list("Baseline"             = rob_D_g_base,
       "LF x Capacity"        = rob_D_g_inter,
       "Low capacity states"  = rob_D_g_low,
       "High capacity states" = rob_D_g_high),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit = "AIC|BIC|Log.Lik|RMSE",
  title = "Robustness D: Growth — Heterogeneous Effects by State Capacity",
  notes = "State capacity proxied by lagged log GSDP per capita, mean-centred in the interaction model. Low/high split at the median.",
  output = "gt"
)
gt::gtsave(tab_D_growth, file.path(RESULTS_DIR, "robustness-D-growth-interaction.png"),
           vwidth = 2400, vheight = 1400, zoom = 2)

rob_D_e_base  <- feols(edu_gdp_share ~ lf_lang_2011 + log_gdp_lag + rf + school_age_share_2011 + urban_share_2011 | year, data = edu_panel)
rob_D_e_inter <- feols(edu_gdp_share ~ lf_lang_2011 * gdp_lag_c   + rf + school_age_share_2011 + urban_share_2011 | year, data = edu_panel)
rob_D_e_low   <- feols(edu_gdp_share ~ lf_lang_2011 + log_gdp_lag + rf + school_age_share_2011 + urban_share_2011 | year, data = edu_panel %>% filter(high_cap == 0))
rob_D_e_high  <- feols(edu_gdp_share ~ lf_lang_2011 + log_gdp_lag + rf + school_age_share_2011 + urban_share_2011 | year, data = edu_panel %>% filter(high_cap == 1))

tab_D_edu <- modelsummary(
  list("Baseline"             = rob_D_e_base,
       "LF x Capacity"        = rob_D_e_inter,
       "Low capacity states"  = rob_D_e_low,
       "High capacity states" = rob_D_e_high),
  statistic = "({std.error})", stars = TRUE, fmt = 3,
  gof_omit = "AIC|BIC|Log.Lik|RMSE",
  title = "Robustness D: Education — Heterogeneous Effects by State Capacity",
  notes = "State capacity proxied by lagged log GSDP per capita, mean-centred in the interaction model. Low/high split at the median.",
  output = "gt"
)
gt::gtsave(tab_D_edu, file.path(RESULTS_DIR, "robustness-D-edu-interaction.png"),
           vwidth = 2400, vheight = 1400, zoom = 2)

cat("✓ Test D complete: heterogeneous effects tables saved\n")


# -----------------------------------------------------------------------------
# ROBUSTNESS SUMMARY
# -----------------------------------------------------------------------------

cat("\n========== ROBUSTNESS SUMMARY: LF coefficient on education spending ==========\n")
coef_summary <- tibble(
  Test = c(
    "Baseline (e4)",
    "A: Drop Delhi",
    "A: Drop Goa",
    "A: Drop both",
    "B: 2001 LF",
    "B: 2001 MTF",
    "C: Polarization (MRQ)",
    "C: Frac + Pol",
    "D: Low capacity states",
    "D: High capacity states"
  ),
  Coefficient = round(c(
    coef(rob_A_e_base)["lf_lang_2011"],
    coef(rob_A_e_no_delhi)["lf_lang_2011"],
    coef(rob_A_e_no_goa)["lf_lang_2011"],
    coef(rob_A_e_no_both)["lf_lang_2011"],
    coef(rob_B_e_2001)["lf_lang_2001"],
    coef(rob_B_e_mt)["lf_mt_2001"],
    coef(rob_C_e_pol)["pol_lang_2011"],
    coef(rob_C_e_both)["lf_lang_2011"],
    coef(rob_D_e_low)["lf_lang_2011"],
    coef(rob_D_e_high)["lf_lang_2011"]
  ), 3)
)

print(coef_summary)
cat("==============================================================================\n")
cat("If all coefficients are positive and broadly stable, your education finding is robust.\n\n")

cat("✓ All tables saved to: ", RESULTS_DIR, "\n")
