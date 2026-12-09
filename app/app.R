library(shiny)
library(dplyr)
library(purrr)
library(ggplot2)
library(readr)
library(stringr)
library(tibble)
library(DT)


# Detailed explorer datasets are maintained in the category-specific dashboards.
# The collection overview uses only the overview, data-quality, and variable-completeness files below.

# Prefer the updated Excel overview; retain the existing CSV as a fallback.
# Both files are expected in the dashboard's data/ directory.
overview_xlsx_path <- "data/rolls_collection_overview.xlsx"
overview_csv_path <- "data/rolls_collection_overview(Overview).csv"

if (file.exists(overview_xlsx_path)) {
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Install the readxl package to load data/rolls_collection_overview.xlsx")
  }
  overview <- tibble::as_tibble(readxl::read_excel(
    overview_xlsx_path, sheet = "Overview", na = c("", "NA")
  ))
} else if (file.exists(overview_csv_path)) {
  overview <- readr::read_csv(
    overview_csv_path, locale = readr::locale(encoding = "Windows-1252"),
    show_col_types = FALSE, na = c("", "NA")
  )
} else {
  stop("Overview not found: put rolls_collection_overview.xlsx in app/data/ (or retain the existing overview CSV).")
}

overview_original_columns <- names(overview)
# Shared study labels: collection overview years and assignment names.
canonical_study_labels <- c(
  "11day_ps" = "2004 Eleven-Day Portion Size",
  "1day_edxfat" = "1999 One-Day Density Fat",
  "2day_ed" = "1996/2006 Two-Day Energy Density",
  "2day_ps" = "2002 Two-Day Portion Size",
  "2day_psxed" = "2003 Two-Day Portion Density",
  "5day_ed" = "2016 Five-Day Energy Density",
  "5day_fv" = "2017 Five-Day Veg Fruit",
  "5day_ps" = "2015 Five-Day Portion Size",
  "air_preload" = "1999 Air Volume Satiety",
  "apple_preload" = "2005 Apple Form Preload",
  "bev_ps" = "2004 Beverage Portion Size",
  "bev_type" = "2003 Beverage Type Intake",
  "buffet_plate_size" = "Buffet Plate Size",
  "cafeteria_ps" = "2002 Restaurant Portion Size",
  "carrot_ps" = "2006 Carrot Portion Kids",
  "cereal_vol" = "2011 Cereal Volume Breakfast",
  "cereal_vol_kids" = "2011 Cereal Volume Kids",
  "chef_ed" = "2008 Chef Menu Calories",
  "chef_ps" = "2004 Chef Portion Opinions",
  "chip_ps" = "2001 Chip Portion Size",
  "depo" = "1997 Hormone Contraceptive and Intake",
  "eatdis" = "1990/1991 ED Behavior Olfaction",
  "eatdis_deprivation" = "ED Overnight Fast",
  "eatdis_mealtime" = "ED Mealtime Video",
  "eatdis_salad_preload" = "1990 ED Salad Preload",
  "eatdis_vas_hourly" = "ED Hourly Ratings",
  "eatdis_yogurt" = "Bulimia Yogurt Preload",
  "ed_info" = "2000 Energy Density Information",
  "ed_methods" = "2010 Energy Density Methods",
  "ed_weightloss" = "2003 Energy Density Weightloss",
  "edxe" = "2009 Entree Content Density",
  "edxfat" = "1997 Energy Density Fat",
  "edxps" = "2001 Density Portion Combined",
  "elderly_cookie" = "1996 Older Adult Cookie Intake",
  "elderly_yogurt_preload" = "1992 Older Adults Yogurt Preload",
  "entrée_int" = "2010 Entree Satiety Assessment",
  "fat_pref" = "2000 Fat Preference Survey",
  "fruit_veg_ps" = "2008 Fruit Veg Portion",
  "fv_variety" = "2011 Fruit Veg Snack",
  "ig_volume_preload" = "1997 IG Liquid Volume",
  "iv_ig_preloads" = "1991 Nutrient Delivery IV IG",
  "kids_mac" = "1995 Kids Macaroni Portion",
  "kids_psxed" = "2013 Preschool Density Portion",
  "leaps_weightloss" = "2012 LEAPS Weightloss Trial",
  "lemonade_meals" = "1991 Lemonade Meal Intake",
  "liquid_vas" = "2002 Liquid Taste Ratings",
  "mac_ed" = "2005 Kids Macaroni Density",
  "mac_edxps" = "2006 Kids ED x PS",
  "mac_portion" = "2000 Macaroni Portion Size",
  "mac_ps_birch" = "2007 Macaroni Portion Birch",
  "milk_edxps" = "2014 Milk Type Amount",
  "milk_sss" = "1997 Milk Volume Satiety",
  "milk_sss_tastetest" = "1997 Milk Satiety TasteTest",
  "nutred_hormones" = "2010 ED Hormones Weightloss",
  "olestra_chip" = "1994 Olestra Chip Labels",
  "olestra_soup_preload" = "1993 Olestra Soup Preload",
  "peanut_vas" = "1996 Peanut Taste Ratings",
  "plate_size" = "2002 Plate Size Intake",
  "plate_spoon_size" = "Plate Spoon Size",
  "platesize_series" = "2002-2005 Platesize Series",
  "png_fat" = "1997 PNG Fat Preload",
  "portion_choice" = "2015 Portion Option Choice",
  "portion_survey" = "2020 Portion Selection Liking",
  "premier_ed" = "2004 PREMIER Energy Density",
  "protien_dose" = "2008 Protein Content Dose",
  "ps_cost" = "2015 Meal Cost Portion",
  "ps_est" = "2002 Portion Size Estimation",
  "ps_susceptibility" = "2013 Portion Susceptibility Meal",
  "ps_susceptibility_leaps" = "2013 Trained Portion Susceptibility",
  "ps_togo" = "2016 Doggy Bag Portion",
  "psxsatiety" = "2017 Bite Rate Portion",
  "psxvariety" = "2022 Sequential vs Simultaneous Variety",
  "reno_diet_records" = "2000 Reno Diet Records",
  "riseq" = "2019 Reasons Stop Eating",
  "salad_preload" = "2003 Salad Course Preload",
  "salad_timing" = "2006 Salad Timing Satiety",
  "salad_timing2" = "2008 Salad Timing Followup",
  "sand_ps" = "2001 Sandwich Portion Size",
  "selfserve_snack" = "2020 Self-Serve Snack Choice",
  "sibutramine" = "1995 Sibutramine Food Intake",
  "snack_air" = "2004 Snack Air Incorporation",
  "sociofeed_dannys_dinner" = "1990 Social Facilitation",
  "soup_casserole_preload" = "1988 Soup Casserole Water",
  "soup_preload" = "2006 Soup Preload Variety",
  "soup_preload_time" = "1999 Soup Preload Timing",
  "soup_ps" = "2009 Vegetable Soup Portion",
  "soup_wl" = "2001 Soup Weight Loss",
  "sss_pasta" = "1997 Pasta Sensory Satiety",
  "sss_yogurt" = "1990 Yogurt Satiety by Age",
  "tomato_snack" = "2012 Tomato Snack Intake",
  "veg_add_sub" = "2007 Vegetable Portion Strategy",
  "veg_ed" = "2008 Hidden Vegetable Density",
  "veg_ed_kids" = "2010 Kids Hidden Vegetables",
  "veg_palitability" = "2018 Vegetable Flavor Portion",
  "veg_variety" = "2007/2008 Vegetable Variety Adults",
  "volume_preload" = "1996 Volume Satiety Men",
  "volume_preload_tastetest" = "1996 Volume Satiety TasteTest",
  "waterin_out" = "1997 Water In Out",
  "whole_vs_parts" = "1988 Sandwich Unit Size",
  "yogurt_preload" = "1991 Yogurt Preload Info"
)
study_name <- function(x) {
  key <- tolower(trimws(as.character(x)))
  key[key == "mac_protion" & !is.na(key)] <- "mac_portion"
  key <- sub("^[0-9]{4}_", "", key)
  aliases <- c(mac_ps = "mac_portion", sandwich_ps = "sand_ps", ps_choice = "portion_choice", sss_age_yogurt = "sss_yogurt", ivig_preload = "iv_ig_preloads", edxps_entree = "entrée_int", eatdis_hourly = "eatdis_vas_hourly")
  hit <- match(key, names(aliases)); key[!is.na(hit)] <- unname(aliases[hit[!is.na(hit)]])
  label <- unname(canonical_study_labels[key])
  fallback <- str_to_title(str_replace_all(key, "_", " "))
  ifelse(is.na(label) | !nzchar(label), fallback, label)
}


# Optional study-specific repository links. These columns can be added to the
# overview CSV as data_doi and methods_archive (or with spaces in the names).
# Missing values remain blank; publication DOIs are not used as data DOIs.
find_optional_column <- function(data, aliases) {
  normalized <- tolower(gsub("[^a-z0-9]", "", names(data)))
  candidates <- tolower(gsub("[^a-z0-9]", "", aliases))
  match_index <- match(candidates, normalized)
  match_index <- match_index[!is.na(match_index)]
  if (length(match_index) == 0) return(rep(NA_character_, nrow(data)))
  as.character(data[[match_index[1]]])
}

overview$data_doi_link <- find_optional_column(
  overview, c("data_doi", "data doi", "dataset_doi", "dataset doi")
)
overview$methods_archive_link <- find_optional_column(
  overview, c("methods_archive", "methods archive", "methods_archive_url")
)

# A separate study-to-link file is optional. It may contain columns:
# study, data_doi, methods_archive. This lets links be maintained without
# changing the existing overview CSV.
repository_links_path <- "data/study_repository_links.csv"
if (file.exists(repository_links_path)) {
  repository_links <- read_csv(repository_links_path, show_col_types = FALSE,
                               na = c("", "NA"))
  if ("study" %in% names(repository_links)) {
    repository_links <- repository_links %>%
      mutate(study = as.character(study)) %>%
      distinct(study, .keep_all = TRUE)
    repository_links$data_doi_lookup <- find_optional_column(
      repository_links, c("data_doi", "data doi", "dataset_doi")
    )
    repository_links$methods_archive_lookup <- find_optional_column(
      repository_links, c("methods_archive", "methods archive", "methods_archive_url")
    )
    overview <- overview %>%
      left_join(
        repository_links %>% select(study, data_doi_lookup, methods_archive_lookup),
        by = "study"
      ) %>%
      mutate(
        data_doi_link = coalesce(na_if(data_doi_link, ""), data_doi_lookup),
        methods_archive_link = coalesce(na_if(methods_archive_link, ""), methods_archive_lookup)
      ) %>%
      select(-data_doi_lookup, -methods_archive_lookup)
  }
}


# The overview's data_doi column is authoritative. Do not overwrite its
# individual dataset/study links with older hard-coded study-level DOI lists.

# ============================================================
# DATA QUALITY
# ============================================================
# Generated by the rolls-metadata pipeline.
#
# Study-level groups:
#   All data
#   Measured intake
#   Macronutrient intake
#   Total intake
#   Questionnaire data

data_quality_path <- "data/dashboard_data_quality.csv"
dataset_data_quality_path <- "data/dashboard_dataset_data_quality.csv"

if (!file.exists(data_quality_path)) {
  stop(
    paste0(
      "The study-level dashboard data quality CSV was not found.\n\n",
      "Run the rolls-metadata pipeline through Script 08, then copy:\n",
      "outputs/dashboard_data_quality.csv\n\n",
      "to:\n",
      "app/data/dashboard_data_quality.csv"
    )
  )
}

if (!file.exists(dataset_data_quality_path)) {
  stop(
    paste0(
      "The dataset-level dashboard data quality CSV was not found.\n\n",
      "Run the rolls-metadata pipeline through Script 08, then copy:\n",
      "outputs/dashboard_dataset_data_quality.csv\n\n",
      "to:\n",
      "app/data/dashboard_dataset_data_quality.csv"
    )
  )
}

data_quality <- read_csv(
  data_quality_path,
  show_col_types = FALSE,
  na = c("", "NA")
)

dataset_data_quality <- read_csv(
  dataset_data_quality_path,
  show_col_types = FALSE,
  na = c("", "NA")
)

variable_completeness_path <- "data/dashboard_variable_completeness.csv"

if (!file.exists(variable_completeness_path)) {
  stop(
    paste0(
      "The variable-level completeness CSV was not found.\n\n",
      "Copy outputs/dashboard_variable_completeness.csv from the rolls-metadata project to:\n",
      "app/data/dashboard_variable_completeness.csv"
    )
  )
}

variable_completeness <- read_csv(
  variable_completeness_path,
  show_col_types = FALSE,
  na = c("", "NA")
)

variable_completeness_required <- c(
  "study",
  "Dataset",
  "Variable",
  "Type",
  "Total observations",
  "Complete observations",
  "Missing observations",
  "% complete",
  "% missing"
)

variable_completeness_missing <- setdiff(
  variable_completeness_required,
  names(variable_completeness)
)

if (length(variable_completeness_missing) > 0) {
  stop(
    paste(
      "The variable-level completeness CSV is missing these required columns:",
      paste(variable_completeness_missing, collapse = ", ")
    )
  )
}

variable_completeness <- variable_completeness %>%
  mutate(
    study = as.character(study),
    study_display = study_name(study)
  )

dataset_explorer_study_choices <- sort(unique(variable_completeness$study_display))
dataset_explorer_variable_choices <- sort(unique(variable_completeness$Variable))

data_quality_required <- c(
  "study",
  "# variables observed",
  "Total data points",
  "Total missing",
  "% missing overall",
  "% data present",
  "Mean % missing by participant",
  "Range of % missing by participant",
  "# complete cases",
  "# participants ≥85% complete",
  "Intake macros computed"
)

dataset_data_quality_required <- c(
  "study",
  "Dataset",
  "# variables observed",
  "Total data points",
  "Total missing",
  "% missing overall",
  "% data present",
  "Mean % missing by participant",
  "Range of % missing by participant",
  "# complete cases",
  "# participants ≥85% complete"
)

data_quality_missing <- setdiff(data_quality_required, names(data_quality))
dataset_data_quality_missing <- setdiff(
  dataset_data_quality_required,
  names(dataset_data_quality)
)

if (length(data_quality_missing) > 0) {
  stop(
    paste(
      "The study-level dashboard data quality CSV is missing these required columns:",
      paste(data_quality_missing, collapse = ", ")
    )
  )
}

if (length(dataset_data_quality_missing) > 0) {
  stop(
    paste(
      "The dataset-level dashboard data quality CSV is missing these required columns:",
      paste(dataset_data_quality_missing, collapse = ", ")
    )
  )
}

data_quality <- data_quality %>%
  mutate(
    study = as.character(study),
    study_display = study_name(study),
    `Data group` = factor(
      `Data group`,
      levels = c(
        "All data",
        "Demographic data",
        "Measured intake",
        "Macronutrient intake",
        "Questionnaire data"
      )
    )
  )

# Remove only records that are actually the mealtime dataset/study.
# Keep the regular 1992 EatDis deprivation study.
data_quality <- data_quality %>%
  filter(
    !str_detect(
      study,
      regex("mealtime", ignore_case = TRUE)
    ),
    !str_detect(
      study_display,
      regex("mealtime", ignore_case = TRUE)
    )
  )

dataset_data_quality <- dataset_data_quality %>%
  mutate(
    study = as.character(study),
    study_display = study_name(study)
  ) %>%
  filter(
    !str_detect(
      study,
      regex("mealtime", ignore_case = TRUE)
    ),
    !str_detect(
      study_display,
      regex("mealtime", ignore_case = TRUE)
    ),
    !str_detect(
      Dataset,
      regex("mealtime", ignore_case = TRUE)
    )
  )

# Build the dropdown after removing only the mealtime entry.
data_quality_study_choices <- sort(
  unique(data_quality$study_display)
)

overview_required <- c(
  "study", "year", "location", "sample_age", "sample_sex",
  "dataset", "study_n", "sub_n", "pub_doi"
)

overview_missing <- setdiff(overview_required, names(overview))

if (length(overview_missing) > 0) {
  stop(
    paste(
      "The overview file is missing these required columns:",
      paste(overview_missing, collapse = ", ")
    )
  )
}

# Variables marked 1 are treated as present. Blank cells, 0, 2, and text such
# as "missing" do not count as a positive occurrence in the filters.
positive_flag <- function(x) {
  numeric_x <- suppressWarnings(as.numeric(as.character(x)))
  !is.na(numeric_x) & numeric_x == 1
}

format_doi_links <- function(x, study_name) {
  if (is.na(x) || !nzchar(str_trim(as.character(x)))) {
    return("")
  }
  
  doi_values <- str_split(as.character(x), "\\s*;\\s*", simplify = FALSE)[[1]]
  doi_values <- str_trim(doi_values)
  doi_values <- doi_values[nzchar(doi_values)]
  
  study_word <- str_split(
    str_trim(str_to_title(str_replace_all(as.character(study_name), "_", " "))),
    "\\s+",
    simplify = FALSE
  )[[1]][1]
  
  links <- vapply(
    seq_along(doi_values),
    function(i) {
      doi_value <- doi_values[i]
      link_url <- doi_value
      
      if (!str_detect(link_url, regex("^https?://", ignore_case = TRUE))) {
        link_url <- paste0(
          "https://doi.org/",
          str_remove(link_url, regex("^doi:\\s*", ignore_case = TRUE))
        )
      }
      
      link_text <- if (length(doi_values) > 1) {
        paste("Paper", i, "DOI")
      } else {
        "Paper DOI"
      }
      
      paste0(
        '<a href="',
        htmltools::htmlEscape(link_url, attribute = TRUE),
        '" target="_blank" rel="noopener noreferrer">',
        htmltools::htmlEscape(link_text),
        '</a>'
      )
    },
    character(1)
  )
  
  paste(links, collapse = "<br>")
}

# Format repository identifiers as safe clickable links when supplied.
format_repository_link <- function(x, label) {
  if (is.na(x) || !nzchar(str_trim(as.character(x)))) return("")
  value <- str_trim(as.character(x))
  if (str_detect(value, regex("^https?://", ignore_case = TRUE))) {
    url <- value
  } else if (str_detect(value, regex("^(doi:)?10\\.", ignore_case = TRUE))) {
    url <- paste0("https://doi.org/", str_remove(value, regex("^doi:", ignore_case = TRUE)))
  } else {
    return("")
  }
  paste0('<a href="', htmltools::htmlEscape(url, attribute = TRUE),
         '" target="_blank" rel="noopener noreferrer">',
         htmltools::htmlEscape(label), '</a>')
}

# Format one or several dataset DOIs as clickable links.
format_data_doi_links <- function(x) {
  if (is.na(x) || !nzchar(str_trim(as.character(x)))) return("")
  doi_values <- str_split(as.character(x), "\\s*;\\s*")[[1]]
  doi_values <- str_trim(doi_values)
  doi_values <- doi_values[nzchar(doi_values)]
  links <- vapply(seq_along(doi_values), function(i) {
    label <- if (length(doi_values) > 1) paste("Data DOI", i) else "Data DOI"
    format_repository_link(doi_values[i], label)
  }, character(1))
  paste(links, collapse = "<br>")
}

study_method_choices <- c(
  "Sensory-specific satiety" = "sss",
  "Preload before measured intake" = "preload_used",
  "Energy-density manipulation" = "ed_manipulation",
  "Portion-size manipulation" = "ps_manipulation",
  "Volume manipulation" = "volume_manipulation",
  "Fat-content manipulation" = "fat_manipulation",
  "Food-form manipulation" = "food_form",
  "Microstructure/coded videos" = "microstructure",
  "Eating-disorder sample" = "eating_disorder",
  "Weight-loss sample or intervention" = "weight_loss",
  "Obesity sample" = "obesity",
  "Social-context manipulation" = "social_context"
)

study_method_choices <- study_method_choices[
  study_method_choices %in% names(overview)
]

demographic_choices <- c(
  "Age" = "age",
  "Sex" = "sex",
  "Race" = "race",
  "Socioeconomic status" = "ses",
  "BMI" = "bmi"
)

demographic_choices <- demographic_choices[
  demographic_choices %in% names(overview)
]

intake_measure_choices <- c(
  "Recall intake" = "recall_intake",
  "Measured intake" = "measured_intake",
  "Pre/post-meal questions" = "pre_post_meal_q",
  "Food preference" = "food_preference",
  "Eating duration" = "eat_duration",
  "Substance use" = "substance_use",
  "Current-status questions" = "current_status_q"
)

intake_measure_choices <- intake_measure_choices[
  intake_measure_choices %in% names(overview)
]

nutrient_columns <- intersect(
  c("cho_intake", "fat_intake", "pro_intake", "fiber_intake"),
  names(overview)
)

questionnaire_choices <- c(
  "Zung" = "zung",
  "EAT" = "eat",
  "EDI" = "edi",
  "EI" = "ei",
  "Beck" = "beck",
  "BSQ" = "bsq",
  "QEWP-R" = "qewp-r",
  "DEBQ" = "debq",
  "PFS" = "pfs",
  "CFQ" = "cfq",
  "UPSIT" = "upsit"
)

questionnaire_choices <- questionnaire_choices[
  questionnaire_choices %in% names(overview)
]

if (!"dashboard_name" %in% names(overview)) {
  overview$dashboard_name <- NA_character_
}

overview <- overview %>%
  filter(!is.na(study) & nzchar(str_trim(as.character(study)))) %>%
  mutate(
    study = as.character(study),
    dataset = as.character(dataset),
    study_display = study_name(study),
    dataset_display = if_else(
      is.na(dataset) | !nzchar(str_trim(dataset)),
      "",
      str_to_title(str_replace_all(dataset, "_", " "))
    )
  ) %>%
  add_count(study, name = "rows_in_study") %>%
  mutate(
    sample_size = if_else(
      rows_in_study > 1 & !is.na(suppressWarnings(as.numeric(sub_n))),
      suppressWarnings(as.numeric(sub_n)),
      suppressWarnings(as.numeric(study_n))
    )
  )

location_choices <- sort(unique(na.omit(as.character(overview$location))))
year_choices <- sort(unique(na.omit(overview$year)))
age_group_choices <- sort(unique(na.omit(as.character(overview$sample_age))))
sex_composition_choices <- sort(unique(na.omit(as.character(overview$sample_sex))))

app_css <- "

.navbar .dropdown-menu {
  min-width: 250px;
  padding: 6px 0;
  background: #ffffff;
  border: 1px solid #b8d6ea;
  border-radius: 8px;
}
.navbar .dropdown-menu a.rolls-dashboard-link {
  display: block;
  margin: 0 !important;
  padding: 10px 16px !important;
  border: 0 !important;
  border-radius: 0 !important;
  color: #005b8f !important;
  background: #ffffff !important;
  font-size: 15px !important;
  font-weight: 600 !important;
  white-space: normal;
  text-decoration: none;
}
.navbar .dropdown-menu a.rolls-dashboard-link:hover,
.navbar .dropdown-menu a.rolls-dashboard-link:focus {
  background: #eaf4fb !important;
}

body {
  background: #ffffff;
}

.navbar {
  background-color: #eaf4fb !important;
  border-bottom: 1px solid #b8d6ea !important;
  min-height: 64px;
}

.navbar .navbar-brand {
  color: #005b8f !important;
  font-size: 22px !important;
  font-weight: 700 !important;
  padding-top: 18px !important;
  padding-bottom: 18px !important;
}

.navbar .nav-link {
  background-color: #ffffff !important;
  color: #005b8f !important;
  font-size: 17px !important;
  font-weight: 700 !important;
  margin: 8px 4px !important;
  padding: 12px 16px !important;
  border: 1px solid #b8d6ea !important;
  border-radius: 8px !important;
}

.navbar .nav-link:hover,
.navbar .nav-link:focus,
.navbar .nav-item.active .nav-link,
.navbar .nav-link.active {
  background-color: #ffffff !important;
  color: #005b8f !important;
  border-color: #005b8f !important;
  box-shadow: none !important;
}

.well,
.card-like {
  background: #ffffff;
  border: 1px solid #d6e4ef;
  border-radius: 14px;
  padding: 18px;
}

a:focus,
button:focus,
input:focus,
select:focus {
  outline: 3px solid #0072B2 !important;
  outline-offset: 2px;
}

.section-title {
  color: #005b8f;
  font-weight: 700;
  margin-bottom: 16px;
}

.tab-page-title {
  color: #005b8f;
  font-size: 28px;
  font-weight: 700;
  line-height: 1.2;
  margin-top: 10px;
  margin-bottom: 18px;
}

.home-hero {
  max-width: 1050px;
  margin: 35px auto 0 auto;
}

.home-photo {
  width: 100%;
  max-width: 310px;
  height: auto;
  border-radius: 12px;
  border: 1px solid #d6e4ef;
  display: block;
  margin: 0 auto 24px auto;
}

.home-copy {
  font-size: 17px;
  line-height: 1.65;
}

.home-link {
  display: inline-block;
  margin-top: 10px;
  font-weight: 700;
}

.home-contact {
  margin-top: 35px;
  padding-top: 20px;
  border-top: 1px solid #d6e4ef;
  font-size: 15px;
  line-height: 1.6;
}
"

rolls_back <- function(id) {
  actionButton(paste0("rolls_back_", id), "← Back",
               class = "rolls-back-button btn-default",
               style = "margin-top: 14px; margin-bottom: 8px;")
}

ui <- navbarPage(
  title = "Rolls Collection",
  id = "main_navigation",
  header = tags$head(
    tags$style(HTML(app_css)),
    tags$script(HTML("
      $(function() {
        var links = {
          external_collection: 'https://penn-state-rolls-collection.github.io/rolls-data-explorer/',
          external_adult: 'https://penn-state-rolls-collection.github.io/adult-portion-size/',
          external_sensory: 'https://penn-state-rolls-collection.github.io/adult-sss/'
        };
        Object.keys(links).forEach(function(key) {
          var a = document.querySelector('a[data-value=' + key + ']');
          if (!a) return;
          a.removeAttribute('data-toggle');
          a.removeAttribute('data-bs-toggle');
          a.removeAttribute('data-value');
          a.removeAttribute('role');
          a.removeAttribute('aria-controls');
          a.removeAttribute('aria-selected');
          a.removeAttribute('tabindex');
          a.setAttribute('href', links[key]);
          a.setAttribute('target', '_blank');
          a.setAttribute('rel', 'noopener noreferrer');
          a.classList.add('rolls-dashboard-link');
          a.addEventListener('click', function(e) { e.stopPropagation(); });
        });
      });
    ")),
    
    tags$script(
      HTML("
        $(document).on('click', '.study-quality-link', function(e) {
          e.preventDefault();
          var study = $(this).attr('data-study');
          Shiny.setInputValue(
            'study_quality_click',
            {
              study: study,
              nonce: Date.now() + Math.random()
            },
            {priority: 'event'}
          );
        });
      ")
    )
  ),
  
  tabPanel(
    "Home",
    fluidPage(
      rolls_back("home"),
      div(
        class = "home-hero",
        fluidRow(
          column(
            width = 4,
            tags$img(
              src = "Barbara.jpg",
              onerror = "this.onerror=null;this.src='https://raw.githubusercontent.com/penn-state-rolls-collection/rolls-data-explorer/main/app/www/Barbara.jpg';",
              alt = "Barbara J. Rolls",
              class = "home-photo"
            )
          ),
          column(
            width = 8,
            h1(class = "section-title", "Rolls Collection"),
            div(
              class = "home-copy",
              p(
                "The Rolls Collection brings together curated data and documentation ",
                "from studies led by Barbara J. Rolls and the Laboratory for the Study ",
                "of Human Ingestive Behavior. The collection includes information on ",
                "study design, participants, questionnaires, eating behavior, and food intake."
              ),
              h3("Explore the Rolls Collection"),
              tags$ul(
                tags$li(tags$strong(tags$a(href = "https://penn-state-rolls-collection.github.io/rolls-data-explorer/", target = "_blank", rel = "noopener noreferrer", "Collection Overview"), ": "), "Use the Collection Overview to browse studies across the full Rolls Collection, review data quality, and identify available datasets and variables."),
                tags$li(tags$strong("View studies in detail: "),
                        tags$a(href = "https://penn-state-rolls-collection.github.io/adult-portion-size/", target = "_blank", rel = "noopener noreferrer", "Adult Portion Size"),
                        ", Energy Density, Variety, ",
                        tags$a(href = "https://penn-state-rolls-collection.github.io/adult-sss/", target = "_blank", rel = "noopener noreferrer", "Sensory-Specific Satiety"),
                        ", and Child Studies.")
              ),
              tags$a(
                href = "https://scholarsphere.psu.edu/resources/52cfbdb6-d420-4a5c-a85a-4e5aa099e519",
                target = "_blank",
                rel = "noopener noreferrer",
                class = "home-link",
                "View the Rolls Collection in ScholarSphere"
              )
            )
          )
        ),
        div(
          class = "home-contact",
          p(
            tags$strong("Questions about the collection: "),
            tags$a(
              href = "mailto:researchdatastewardshipprogram@PennStateOffice365.onmicrosoft.com",
              "researchdatastewardshipprogram@PennStateOffice365.onmicrosoft.com"
            )
          ),
          p(
            tags$strong("Dashboard curated and maintained by Alaina Pearce: "),
            tags$a(
              href = "mailto:azp271@psu.edu",
              "azp271@psu.edu"
            )
          ),
          p(
            tags$strong("Barbara J. Rolls, Ph.D.: "),
            tags$a(
              href = "mailto:bjr4@psu.edu",
              "bjr4@psu.edu"
            )
          )
        )
      )
    )
  ),
  
  navbarMenu(
    "Dashboards",
    tabPanel("Collection Overview", value = "external_collection"),
    "----",
    tabPanel("Adult Portion Size", value = "external_adult"),
    tabPanel("Sensory-Specific Satiety", value = "external_sensory")
  ),
  
  tabPanel(
    "README",
    fluidPage(
      rolls_back("readme"),
      
      h2(class = "tab-page-title", "README"),
      p(
        "This page provides a guide to the Rolls Collection dashboard, including how to navigate the dashboard, ",
        "how to use the Study Overview filters, and what information is available on each tab."
      ),
      
      tags$hr(),
      
      h3("How to use the dashboard"),
      p(
        "A useful place to start is the Study Overview tab. Use its filters to identify studies with the characteristics, ",
        "measures, or questionnaires you are interested in. Click a study name to open the Data Quality tab with that study selected. ",
        "Use Dataset Explorer to identify datasets and variables available across the collection."
      ),
      
      h3("Study Overview"),
      p(
        "The Study Overview tab can be searched by study name, dataset, location, year, or DOI. ",
        "The filters can also be used to narrow studies by study methods and sample characteristics, macronutrients, ",
        "demographic variables, and questionnaires or related measures."
      ),
      
      h4("Study methods and sample characteristics"),
      tags$ul(
        tags$li(tags$strong(tags$a(href = "https://penn-state-rolls-collection.github.io/adult-sss/", target = "_blank", rel = "noopener noreferrer", "Sensory-specific satiety"), ": "), "identifies studies involving sensory-specific satiety."),
        tags$li(tags$strong("Preload before measured intake: "), "identifies studies that used a preload before measured intake."),
        tags$li(tags$strong("Energy-density manipulation: "), "identifies studies that manipulated energy density."),
        tags$li(tags$strong(tags$a(href = "https://penn-state-rolls-collection.github.io/adult-portion-size/", target = "_blank", rel = "noopener noreferrer", "Portion-size manipulation"), ": "), "identifies studies that manipulated portion size."),
        tags$li(tags$strong("Volume manipulation: "), "identifies studies that manipulated volume."),
        tags$li(tags$strong("Fat-content manipulation: "), "identifies studies that manipulated fat content."),
        tags$li(tags$strong("Food-form manipulation: "), "identifies studies that manipulated food form."),
        tags$li(tags$strong("Microstructure / coded videos: "), "identifies studies with microstructure or coded-video measures."),
        tags$li(tags$strong("Eating-disorder sample: "), "identifies studies that included an eating-disorder sample."),
        tags$li(tags$strong("Weight-loss sample or intervention: "), "identifies studies with a weight-loss sample or intervention."),
        tags$li(tags$strong("Obesity sample: "), "identifies studies that included an obesity sample."),
        tags$li(tags$strong("Social-context manipulation: "), "identifies studies that manipulated social context.")
      ),
      
      h4("Demographic variables"),
      p(
        "The demographic filters identify studies containing the selected participant characteristics. ",
        "The dashboard currently checks for age, sex, race, socioeconomic status, and BMI when those fields are available."
      ),
      
      h4("Macronutrients"),
      p(
        "The macronutrient filter identifies whether a study contains macronutrient information. ",
        "The Study Overview data currently checks carbohydrate, fat, protein, and fiber intake fields when available."
      ),
      
      h4("Questionnaires and related measures"),
      p(
        "The questionnaire filters identify studies containing the selected questionnaire ",
        "or related measure. These measures assess areas such as eating behavior, mood, ",
        "body image, food-related thoughts, and sensory function."
      ),
      tags$ul(
        tags$li(
          tags$strong("Zung: "),
          "a self-report measure used to assess symptoms related to depression."
        ),
        tags$li(
          tags$strong("EAT (Eating Attitudes Test): "),
          "a questionnaire used to assess attitudes and behaviors associated with disordered eating."
        ),
        tags$li(
          tags$strong("EDI (Eating Disorder Inventory): "),
          "a questionnaire assessing behavioral and psychological characteristics associated with eating disorders."
        ),
        tags$li(
          tags$strong("EI: "),
          "an eating-related questionnaire included in selected studies in the collection."
        ),
        tags$li(
          tags$strong("Beck: "),
          "a self-report measure used to assess symptoms related to depression."
        ),
        tags$li(
          tags$strong("BSQ (Body Shape Questionnaire): "),
          "a questionnaire assessing concerns and feelings related to body shape."
        ),
        tags$li(
          tags$strong("QEWP-R (Questionnaire on Eating and Weight Patterns-Revised): "),
          "a questionnaire used to assess patterns and behaviors related to eating and weight."
        ),
        tags$li(
          tags$strong("DEBQ (Dutch Eating Behavior Questionnaire): "),
          "a questionnaire assessing eating behaviors such as restrained, emotional, and external eating."
        ),
        tags$li(
          tags$strong("PFS (Power of Food Scale): "),
          "a measure of thoughts, feelings, and responses related to the availability and appeal of food."
        ),
        tags$li(
          tags$strong("CFQ: "),
          "a food-related questionnaire included in selected studies in the collection."
        ),
        tags$li(
          tags$strong("UPSIT (University of Pennsylvania Smell Identification Test): "),
          "a standardized measure of odor identification ability."
        )
      ),
      
      tags$hr(),
      
      h3("Data Quality"),
      p(
        "The Data Quality tab summarizes missingness and completeness for a selected study. ",
        "The study-level table summarizes the study overall and by data group, while the dataset-level table provides ",
        "a separate summary for each individual CSV dataset contributing to the study."
      ),
      tags$ul(
        tags$li(tags$strong("All data: "), "all observed variables included in the study."),
        tags$li(tags$strong("Demographic data: "), "participant characteristics such as age, sex, race, BMI, and related demographic measures when available."),
        tags$li(tags$strong("Measured intake: "), "directly measured consumption, such as grams or kcal."),
        tags$li(tags$strong("Macronutrient intake: "), "protein, fat, carbohydrate, and related nutrient measures."),
        tags$li(tags$strong("Questionnaire data: "), "questionnaire, rating, preference, and related self-report measures.")
      ),
      p(
        "The tables report the number of observed variables, total data points, total missing values, overall missingness, ",
        "participant-level missingness, complete cases, and the number of participants who are at least 85% complete."
      ),
      
      tags$hr(),
      
      h3("Dataset Explorer"),
      p(
        "The Dataset Explorer can be used in two ways. Browse a dataset by selecting a study and dataset to view its variables ",
        "and completeness, or search for a variable to see every study and dataset in the collection where that variable appears."
      ),
      
      h3("Detailed study dashboards"),
      p("The Collection Overview dashboard is designed for browsing the full Rolls Collection. More detailed dashboards will focus on major study categories so users can explore category-specific data without loading the entire collection at once."),
      tags$ul(
        tags$li(
          tags$a(
            href = "https://penn-state-rolls-collection.github.io/adult-portion-size/",
            target = "_blank",
            rel = "noopener noreferrer",
            tags$strong("Adult Portion Size")
          ),
          ": detailed dashboard for adult portion-size studies."
        ),
        tags$li(tags$strong("Energy Density: "), "detailed dashboard for energy-density studies."),
        tags$li(tags$strong("Variety: "), "detailed dashboard for variety studies."),
        tags$li(tags$strong("Sensory-Specific Satiety: "), "detailed dashboard for sensory-specific satiety studies."),
        tags$li(tags$strong("Child Studies: "), "detailed dashboard for studies focused on children.")
      ),
      p("The Adult Portion Size dashboard is available now. Links to additional detailed dashboards will be added as they become available."),
      tags$hr(),
      h3("Recommended navigation"),
      tags$ol(
        tags$li("Use Study Overview to identify studies that match your interests."),
        tags$li("Click a study name to review its Data Quality information."),
        tags$li("Use Dataset Explorer to identify datasets and variables available across the collection."),
        tags$li("Use a detailed study-category dashboard when you want to explore category-specific data in more depth.")
      ),
      
      p(
        "Not every study contains every type of measure, questionnaire, demographic variable, or dataset. ",
        "The available options therefore differ across studies."
      )
    )
  ),
  
  tabPanel(
    "Study Overview",
    fluidPage(
      rolls_back("study_overview"),
      div(
        style = "display: flex; gap: 10px; align-items: center; flex-wrap: wrap; margin-top: 14px; margin-bottom: 8px;",
        
        actionButton("clear_overview_filters", "Clear All Filters", class = "btn-default")
      ),
      sidebarLayout(
        sidebarPanel(
          h4("Find studies"),
          textInput(
            inputId = "overview_search",
            label = "Search studies:",
            placeholder = "Study name, dataset, location, year, or DOI"
          ),
          checkboxGroupInput(
            inputId = "overview_methods",
            label = "Study methods and sample characteristics:",
            choices = study_method_choices
          ),
          radioButtons(
            inputId = "overview_nutrients",
            label = "Macronutrients assessed:",
            choices = c(
              "Show all" = "all",
              "Yes" = "yes",
              "No" = "no"
            ),
            selected = "all"
          ),
          checkboxGroupInput(
            inputId = "overview_demographics",
            label = "Demographic variables present:",
            choices = demographic_choices
          ),
          checkboxGroupInput(
            inputId = "overview_questionnaires",
            label = "Questionnaires and related measures:",
            choices = questionnaire_choices
          )
        ),
        mainPanel(
          h2(class = "tab-page-title", "Study Overview"),
          p(
            "Click a study name in the table below to open the Data Quality tab ",
            "with that study automatically selected."
          ),
          DTOutput("study_overview_table")
        )
      )
    )
  ),
  
  tabPanel(
    "Data Quality",
    value = "data_quality",
    fluidPage(
      rolls_back("data_quality"),
      
      h2(class = "tab-page-title", "Data Quality"),
      p(
        "Select a study to view study-level missingness and completeness metrics, ",
        "followed by a breakdown for the individual datasets that contribute to that study."
      ),
      wellPanel(
        selectizeInput(
          inputId = "quality_study",
          label = "Choose a study:",
          choices = data_quality_study_choices,
          selected = if (length(data_quality_study_choices) > 0) {
            data_quality_study_choices[1]
          } else {
            character(0)
          }
        )
      ),
      h4("Study-level summary"),
      p(
        "This table summarizes data availability and missingness across the selected study. ",
        "The All data row describes the study overall, while the remaining rows summarize specific types of variables available in the curated data."
      ),
      DTOutput("data_quality"),
      tags$div(
        class = "card-like",
        style = "margin-top: 18px;",
        tags$strong("Data groups"),
        tags$ul(
          tags$li(tags$strong("All data: "), "all observed variables included in the study."),
          tags$li(tags$strong("Demographic data: "), "participant characteristics such as age, sex, race, BMI, and related demographic measures when available."),
          tags$li(tags$strong("Measured intake: "), "directly measured consumption, such as grams or kcal."),
          tags$li(tags$strong("Macronutrient intake: "), "protein, fat, carbohydrate, and related nutrient measures."),
          tags$li(tags$strong("Questionnaire data: "), "questionnaire, rating, preference, and related self-report measures.")
        )
      ),
      uiOutput("macro_status"),
      tags$hr(),
      h4("Dataset-level detail"),
      p(
        "Each row represents one individual CSV dataset within the selected study. ",
        "The table summarizes the variables and observations available in that dataset, including overall missingness and participant-level completeness. ",
        "Variables that are 100% empty within a dataset are excluded from the missingness denominator."
      ),
      DTOutput("dataset_data_quality")
    )
  ),
  
  tabPanel(
    "Dataset Explorer",
    fluidPage(
      rolls_back("dataset_explorer"),
      
      h2(class = "tab-page-title", "Dataset Explorer"),
      p(
        "Explore the variables available across the Rolls Collection. Browse variables within a specific study and dataset, ",
        "or search for a variable to see where it appears across studies."
      ),
      wellPanel(
        tags$strong("On this page"),
        tags$br(),
        tags$a(href = "#browse-dataset", "Browse a dataset"),
        tags$span("  |  "),
        tags$a(href = "#find-variable", "Find a variable across studies")
      ),
      tags$div(
        id = "browse-dataset",
        style = "scroll-margin-top: 20px;",
        h3(
          style = "font-weight: 700; margin-top: 28px;",
          "Browse a dataset"
        )
      ),
      p(
        "Select a study and dataset to view its variables and variable-level completeness."
      ),
      fluidRow(
        column(
          width = 5,
          selectizeInput(
            inputId = "directory_study",
            label = "Choose a study:",
            choices = dataset_explorer_study_choices,
            selected = dataset_explorer_study_choices[1]
          )
        ),
        column(
          width = 7,
          selectizeInput(
            inputId = "directory_dataset",
            label = "Choose a dataset:",
            choices = character(0)
          )
        )
      ),
      DTOutput("variables_for_dataset"),
      tags$hr(),
      tags$div(
        id = "find-variable",
        style = "scroll-margin-top: 20px;",
        h3(
          style = "font-weight: 700; margin-top: 28px;",
          "Find a variable across studies"
        )
      ),
      p(
        "Select a variable to see every study in the collection where that variable appears."
      ),
      selectizeInput(
        inputId = "directory_variable",
        label = "Choose a variable:",
        choices = dataset_explorer_variable_choices,
        selected = dataset_explorer_variable_choices[1],
        multiple = FALSE,
        options = list(placeholder = "Search for a variable")
      ),
      DTOutput("datasets_for_variable")
    )
  ),
  
  
  
  
)

server <- function(input, output, session) {
  
  back_history <- reactiveVal(character())
  back_current <- reactiveVal(NULL)
  back_target <- reactiveVal(NULL)
  observeEvent(input$main_navigation, {
    next_tab <- input$main_navigation
    old_tab <- isolate(back_current())
    if (identical(next_tab, old_tab)) return()
    if (identical(next_tab, isolate(back_target()))) {
      back_target(NULL)
    } else if (!is.null(old_tab)) {
      back_history(c(isolate(back_history()), old_tab))
    }
    back_current(next_tab)
  }, ignoreNULL = TRUE)
  go_back <- function() {
    history <- isolate(back_history())
    if (length(history)) {
      destination <- tail(history, 1)
      back_history(head(history, -1))
    } else if (!identical(isolate(input$main_navigation), "Home")) {
      destination <- "Home"
    } else {
      return()
    }
    back_target(destination)
    updateNavbarPage(session, "main_navigation", selected = destination)
  }
  observeEvent(input$rolls_back_home, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_readme, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_study_overview, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_data_quality, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_dataset_explorer, go_back(), ignoreInit = TRUE)
  
  observeEvent(input$study_quality_click, {
    req(input$study_quality_click$study)
    
    clicked_study <- input$study_quality_click$study
    
    normalize_study_name <- function(x) {
      x <- tolower(x)
      x <- gsub("^[0-9]{4}\\s+", "", x)
      x <- gsub("[^a-z0-9]", "", x)
      x
    }
    
    clicked_normalized <- normalize_study_name(study_name(clicked_study))
    choice_normalized <- vapply(
      data_quality_study_choices,
      normalize_study_name,
      character(1)
    )
    
    distances <- adist(clicked_normalized, choice_normalized)
    matched_study <- data_quality_study_choices[
      which.min(distances[1, ])
    ]
    
    cat(
      "Clicked:", clicked_study,
      "\nMatched Data Quality study:", matched_study,
      "\n\n"
    )
    
    updateSelectizeInput(
      session = session,
      inputId = "quality_study",
      choices = data_quality_study_choices,
      selected = matched_study
    )
    
    updateNavbarPage(
      session = session,
      inputId = "main_navigation",
      selected = "data_quality"
    )
  }, ignoreInit = TRUE)
  
  
  
  
  # Rebuild the table after clearing to reset DT column searches and pagination.
  overview_table_reset <- reactiveVal(0L)
  
  observeEvent(input$clear_overview_filters, {
    updateTextInput(session, "overview_search", value = "")
    updateCheckboxGroupInput(session, "overview_methods", selected = character(0))
    updateRadioButtons(session, "overview_nutrients", selected = "all")
    updateCheckboxGroupInput(session, "overview_demographics", selected = character(0))
    updateCheckboxGroupInput(session, "overview_questionnaires", selected = character(0))
    overview_table_reset(isolate(overview_table_reset()) + 1L)
  })
  
  overview_filtered <- reactive({
    dat <- overview
    
    search_text <- str_trim(if (is.null(input$overview_search)) "" else input$overview_search)
    if (nzchar(search_text)) {
      searchable_columns <- intersect(
        c("study", "study_display", "dataset", "citation", "location", "year", "sample_age",
          "sample_sex", "description", "related_publications", "pub_doi",
          "data_doi_link", "methods_archive_link"),
        names(dat)
      )
      search_matches <- Reduce(
        `|`,
        lapply(searchable_columns, function(column_name) {
          str_detect(
            coalesce(as.character(dat[[column_name]]), ""),
            regex(search_text, ignore_case = TRUE)
          )
        })
      )
      dat <- dat[search_matches, , drop = FALSE]
    }
    
    selected_characteristics <- c(
      input$overview_methods,
      input$overview_demographics,
      input$overview_questionnaires
    )
    selected_characteristics <- selected_characteristics[
      selected_characteristics %in% names(dat)
    ]
    
    # Retain rows marked 1 for every selected characteristic. Users can select
    # multiple items within a section or combine selections across sections.
    if (length(selected_characteristics) > 0) {
      characteristic_matches <- as.data.frame(
        lapply(dat[selected_characteristics], positive_flag),
        check.names = FALSE
      )
      keep <- rowSums(characteristic_matches, na.rm = TRUE) ==
        length(selected_characteristics)
      dat <- dat[keep, , drop = FALSE]
    }
    
    if (!is.null(input$overview_nutrients) &&
        input$overview_nutrients != "all" &&
        length(nutrient_columns) > 0) {
      nutrient_matches <- as.data.frame(
        lapply(dat[nutrient_columns], positive_flag),
        check.names = FALSE
      )
      any_nutrient_assessed <- rowSums(nutrient_matches, na.rm = TRUE) > 0
      
      if (input$overview_nutrients == "yes") {
        dat <- dat[any_nutrient_assessed, , drop = FALSE]
      } else if (input$overview_nutrients == "no") {
        dat <- dat[!any_nutrient_assessed, , drop = FALSE]
      }
    }
    
    dat
  })
  
  # Display exactly the rows provided in the overview file. The updated
  # spreadsheet already separates Eating Disorders deposits into studies.
  output$study_overview_table <- renderDT({
    overview_table_reset()  # Force a fresh DT widget with no column filters.
    dat <- overview_filtered()
    
    # Publication links come exclusively from the overview CSV's pub_doi column.
    # A DOI can itself contain a semicolon, so never split DOI URLs on ";".
    original_publication_links <- unique(trimws(as.character(overview$pub_doi)))
    original_publication_links <- original_publication_links[
      !is.na(original_publication_links) & nzchar(original_publication_links)
    ]
    paper_link <- function(x, study) {
      if (length(x) != 1L || is.na(x) || !nzchar(trimws(x))) return("")
      x <- trimws(x)
      if (!(x %in% original_publication_links)) return("")
      url <- if (grepl("^https?://", x, ignore.case = TRUE)) x else
        paste0("https://doi.org/", sub("^doi:", "", x, ignore.case = TRUE))
      paste0('<a href="', htmltools::htmlEscape(url, attribute = TRUE),
             '" target="_blank" rel="noopener noreferrer">Paper DOI</a>')
    }
    
    table_data <- dat %>%
      transmute(
        Study = paste0(
          '<a href="#" class="study-quality-link" data-study="',
          htmltools::htmlEscape(as.character(study), attribute = TRUE),
          '">', htmltools::htmlEscape(as.character(study_display)), '</a>'
        ),
        `Sample size` = sample_size,
        `Sample age` = sample_age,
        `Sample sex` = sample_sex,
        Location = location,
        Year = year,
        `Publication DOI` = vapply(seq_len(nrow(dat)), function(i) {
          paper_link(as.character(dat$pub_doi[i]), as.character(dat$study[i]))
        }, character(1)),
        `Data DOI` = vapply(data_doi_link, format_data_doi_links,
                            character(1)),
        `Methods Archive` = vapply(methods_archive_link, format_repository_link,
                                   character(1), label = "Methods Archive")
      )
    
    DT::datatable(as.data.frame(table_data), escape = FALSE,
                  rownames = FALSE, filter = "top",
                  options = list(pageLength = 15, scrollX = TRUE, autoWidth = TRUE))
  })
  
  observeEvent(input$directory_study, {
    req(input$directory_study)
    
    dataset_choices <- variable_completeness %>%
      filter(study_display == input$directory_study) %>%
      distinct(Dataset) %>%
      arrange(Dataset) %>%
      pull(Dataset)
    
    dataset_choices_with_all <- c(
      "All datasets for this study",
      dataset_choices
    )
    
    updateSelectizeInput(
      session,
      "directory_dataset",
      choices = dataset_choices_with_all,
      selected = "All datasets for this study"
    )
  }, ignoreInit = FALSE)
  
  output$variables_for_dataset <- renderDT({
    req(input$directory_study, input$directory_dataset)
    
    result <- variable_completeness %>%
      filter(
        study_display == input$directory_study
      )
    
    if (input$directory_dataset != "All datasets for this study") {
      result <- result %>%
        filter(
          Dataset == input$directory_dataset
        )
    }
    
    result <- result %>%
      transmute(
        Dataset,
        Variable,
        Type,
        `Complete observations`,
        `Total observations`,
        `% complete`
      ) %>%
      arrange(Dataset, Variable)
    
    datatable(
      result,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 15, scrollX = TRUE, autoWidth = TRUE)
    ) %>%
      formatRound(columns = "% complete", digits = 2)
  })
  
  output$datasets_for_variable <- renderDT({
    req(input$directory_variable)
    
    result <- variable_completeness %>%
      filter(Variable == input$directory_variable) %>%
      distinct(study_display) %>%
      transmute(Study = study_display) %>%
      arrange(Study)
    
    datatable(
      result,
      rownames = FALSE,
      filter = "none",
      class = "stripe hover",
      options = list(
        dom = "t",
        paging = FALSE,
        searching = FALSE,
        ordering = TRUE,
        autoWidth = TRUE,
        columnDefs = list(list(className = "dt-left", targets = "_all"))
      )
    )
  })
  
  quality_selected <- reactive({
    req(input$quality_study)
    
    data_quality %>%
      filter(
        study_display == input$quality_study
      )
  })
  
  dataset_quality_selected <- reactive({
    req(input$quality_study)
    
    dataset_data_quality %>%
      filter(
        study_display == input$quality_study
      )
  })
  
  output$data_quality <- renderDT({
    quality_table <- quality_selected() %>%
      arrange(`Data group`) %>%
      transmute(
        `Data group` = as.character(`Data group`),
        `# variables observed` = if_else(
          is.na(`# variables observed`), "NA", format(round(`# variables observed`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `Total data points` = if_else(
          is.na(`Total data points`), "NA", format(round(`Total data points`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `Total missing` = if_else(
          is.na(`Total missing`), "NA", format(round(`Total missing`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `% missing overall` = if_else(
          is.na(`% missing overall`),
          "NA",
          paste0(sprintf("%.2f", `% missing overall`), "%")
        ),
        `Mean % missing by participant` = if_else(
          is.na(`Mean % missing by participant`),
          "NA",
          paste0(sprintf("%.2f", `Mean % missing by participant`), "%")
        ),
        `Range of % missing by participant` = if_else(
          is.na(`Range of % missing by participant`) |
            !nzchar(str_trim(as.character(`Range of % missing by participant`))),
          "NA",
          as.character(`Range of % missing by participant`)
        ),
        `# complete cases` = if_else(
          is.na(`# complete cases`), "NA", format(round(`# complete cases`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `# participants ≥85% complete` = if_else(
          is.na(`# participants ≥85% complete`),
          "NA",
          format(round(`# participants ≥85% complete`), big.mark = ",", scientific = FALSE, trim = TRUE)
        )
      )
    
    datatable(
      quality_table,
      rownames = FALSE,
      options = list(
        dom = "t",
        paging = FALSE,
        searching = FALSE,
        ordering = FALSE,
        scrollX = TRUE,
        autoWidth = TRUE
      )
    )
  })
  
  output$dataset_data_quality <- renderDT({
    dataset_quality_table <- dataset_quality_selected() %>%
      arrange(Dataset) %>%
      transmute(
        Dataset,
        `# variables observed` = if_else(
          is.na(`# variables observed`), "NA", format(round(`# variables observed`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `Total data points` = if_else(
          is.na(`Total data points`), "NA", format(round(`Total data points`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `Total missing` = if_else(
          is.na(`Total missing`), "NA", format(round(`Total missing`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `% missing overall` = if_else(
          is.na(`% missing overall`),
          "NA",
          paste0(sprintf("%.2f", `% missing overall`), "%")
        ),
        `% data present` = if_else(
          is.na(`% data present`),
          "NA",
          paste0(sprintf("%.2f", `% data present`), "%")
        ),
        `Mean % missing by participant` = if_else(
          is.na(`Mean % missing by participant`),
          "NA",
          paste0(sprintf("%.2f", `Mean % missing by participant`), "%")
        ),
        `Range of % missing by participant` = if_else(
          is.na(`Range of % missing by participant`) |
            !nzchar(str_trim(as.character(`Range of % missing by participant`))),
          "NA",
          as.character(`Range of % missing by participant`)
        ),
        `# complete cases` = if_else(
          is.na(`# complete cases`), "NA", format(round(`# complete cases`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `# participants ≥85% complete` = if_else(
          is.na(`# participants ≥85% complete`),
          "NA",
          format(round(`# participants ≥85% complete`), big.mark = ",", scientific = FALSE, trim = TRUE)
        )
      )
    
    datatable(
      dataset_quality_table,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        autoWidth = TRUE
      )
    )
  })
  
  output$macro_status <- renderUI({
    status <- quality_selected() %>%
      pull(`Intake macros computed`) %>%
      na.omit() %>%
      unique()
    
    if (length(status) == 0) {
      status <- "NA"
    } else {
      status <- status[1]
    }
    
    tags$div(
      class = "card-like",
      style = "margin-top: 18px;",
      tags$strong("Intake macros computed: "),
      status
    )
  })
}

shinyApp(ui = ui, server = server)

# adding to push app to Github again

# adding to push app to Github again