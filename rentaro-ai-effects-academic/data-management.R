## set working directory
setwd(here::here("rentaro-ai-effects-academic"))

## libraries
library(tidyverse)
library(readxl)
library(janitor)
library(scales)

## custom function
# custom theme
custom_theme <-
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      size = 16,
      margin = margin(b = 15),
      face = "bold"
    ),
    plot.title.position = "panel",
    plot.subtitle = element_text(
      color = "gray40",
      margin = margin(b = 15),
      size = 12
    ),
    plot.margin = margin(t = 20, r = 20, b = 20, l = 20),
    panel.grid = element_blank(),
    axis.text = element_text(size = 12),
    strip.text = element_text(size = 16, face = "bold"),
    legend.position = "bottom",
    legend.text = element_text(size = 12)
  )

## data management
ai_ms_dta <-
  read_excel("data/ai-data-labeled.xlsx", sheet = 2) |>
  clean_names() |>
  select(-c(timestamp:do_you_agree_to_participate_in_this_study)) |>
  rename(
    "degree" = graduate_degree_program_specialization,
    "year_level" = year_level_as_a_graduate_student,
    "grad_years" = number_of_years_as_a_graduate_student,
    "residence" = residence_address_ex_baybay_city,
    "working_experience" = years_of_working_experience,
    "weekly_allowance" = estimated_weekly_allowance_as_a_graduate_student,
    "gadget_own" = do_you_possess_any_gadgets,
    "gadget_own_type" =  please_select_what_type_of_gadgets_you_own_that_you_use_as_a_graduate_student,
    "internet_availability" = do_you_have_the_internet_connection,
    "internet_source" = source_of_the_internet,
    "internet_provider" = where_do_you_get_the_internet_connection,
    "internet_monthly_budget" = estimated_monthly_budget_for_internet_connection,
    "ai_familiarity" = are_you_familiar_with_ai_tools,
    "ai_use_freq" = how_often_do_you_use_ai,
    "ai_info_source" = where_do_you_get_the_information_about_ai,
    "ai_training" = have_you_attended_any_ai_related_training,
    "ai_tools_used" = which_ai_tools_do_you_use_please_check_all_the_ai_tools_you_use
  )

## recode degree into program and major columns
ai_ms_dta <- ai_ms_dta |>
  mutate(
    degree_lower = str_to_lower(str_squish(degree)),
    program = case_when(
      str_detect(
        degree_lower,
        "magdev|m.*ag.*dev|master.*agri.*dev|master.*agricultural dev"
      ) ~ "MAgDev",
      str_detect(
        degree_lower,
        "m\\.? ?ed|^med$|master of education|master.*educ"
      ) ~ "MEd",
      str_detect(
        degree_lower,
        "^mm$|^mm[- ]|mmbm|management|master.*manag"
      ) ~ "MM",
      str_detect(degree_lower, "phd|doctor of philosophy|doctor") ~ "PhD",
      str_detect(
        degree_lower,
        "ms|master of science|master in science|masters of science"
      ) ~ "MS",
      # bare field names with no degree prefix -> assume MS
      !is.na(degree_lower) &
        !degree_lower %in% c("bsa", "bs chemistry", "mslt") ~ "MS",
      .default = NA_character_
    ),

    major = case_when(
      # MEd majors (check before generic field patterns)
      str_detect(
        degree_lower,
        "m.*ed.*bio|master.*educ.*bio|master of education in bio"
      ) ~ "Biology",
      str_detect(degree_lower, "m.*ed.*chem|master.*educ.*chem") ~ "Chemistry",
      str_detect(
        degree_lower,
        "m.*ed.*pe|m.*ed.*physical|physical ed"
      ) ~ "Physical Education",
      str_detect(degree_lower, "m.*ed.*eng|master.*educ.*eng") ~ "English",

      # fields shared across programs
      str_detect(
        degree_lower,
        "agri.*econ|agecon|ag.*econ|applied econ"
      ) ~ "Agricultural Economics",
      str_detect(degree_lower, "agri.*edu") ~ "Agricultural Education",
      str_detect(degree_lower, "agri.*ext|agex") ~ "Agricultural Extension",
      str_detect(degree_lower, "agron") ~ "Agronomy",
      str_detect(
        degree_lower,
        "animal sci|an sci|ansc|animal science"
      ) ~ "Animal Science",
      str_detect(degree_lower, "animal prod") ~ "Animal Production",
      str_detect(degree_lower, "chem") ~ "Chemistry",
      str_detect(degree_lower, "dev.*com|devcom") ~ "Development Communication",
      str_detect(
        degree_lower,
        "dev.*soc|devsoc|^msds$"
      ) ~ "Development Sociology",
      str_detect(degree_lower, "entomol|entom") ~ "Entomology",
      str_detect(degree_lower, "food sci|fst") ~ "Food Science and Technology",
      str_detect(degree_lower, "forest|^msf$|^msfor$") ~ "Forestry",
      str_detect(degree_lower, "horti") ~ "Horticulture",
      str_detect(
        degree_lower,
        "land admin|^mlam$"
      ) ~ "Land Administration and Management",
      str_detect(degree_lower, "plant breed") ~ "Plant Breeding",
      str_detect(
        degree_lower,
        "plant path|ppath|plant prot"
      ) ~ "Plant Pathology",
      str_detect(degree_lower, "soil sci|^master in soil") ~ "Soil Science",
      str_detect(degree_lower, "tropical ecol|^trec$") ~ "Tropical Ecology",
      str_detect(degree_lower, "biology") ~ "Biology",

      .default = NA_character_
    )
  ) |>
  select(-degree_lower) |>
  relocate(program:major, .after = degree)


## extracting graduate years
ai_ms_dta <- ai_ms_dta |>
  mutate(
    grad_years = case_when(
      is.na(grad_years) | grad_years == "n/a" ~ NA_real_,
      grad_years %in%
        c(
          "5 months",
          "4 months",
          "6 months/half a year",
          "half a year",
          "More than half",
          "0.5 years (half a year)",
          "1st semester",
          "1 semester"
        ) ~ 0.5,
      grad_years == "<1" ~ 0.5,
      grad_years == ">1" ~ 1.0,
      grad_years %in% c("Less than 1 year", "Less than one year") ~ 0.5,
      grad_years == "1 and half" ~ 1.5,
      grad_years == "three" ~ 3,
      TRUE ~ parse_number(grad_years)
    )
  ) |>
  # remove numbers in year level variable
  mutate(year_level = str_remove(year_level, "^\\d+\\s*")) |>
  # extract year of working experience
  mutate(
    working_experience_numeric = case_when(
      is.na(working_experience) |
        str_to_lower(working_experience) %in%
          c("n/a", "n.a.", "none", "na") ~ NA_real_,

      # month-only entries -> convert to fraction of year
      str_detect(str_to_lower(working_experience), "^1 month$") ~ 1 / 12,
      str_detect(str_to_lower(working_experience), "^4 months?$") ~ 4 / 12,
      str_detect(
        str_to_lower(working_experience),
        "^6 months?$|^6months$|^half year|^half a year"
      ) ~ 0.5,
      str_detect(str_to_lower(working_experience), "^8 months?$") ~ 8 / 12,
      str_detect(str_to_lower(working_experience), "^9 months?$") ~ 9 / 12,
      str_detect(str_to_lower(working_experience), "6 months as") ~ 0.5,

      # "Less than a year" / "More than 1 year"
      str_to_lower(working_experience) == "less than a year" ~ 0.5,
      str_to_lower(working_experience) == "more than 1 year" ~ 1.0,

      # fractional written forms
      working_experience == "1/3" ~ 1 / 3,
      working_experience %in%
        c("1 1/2 years", "1&1/2", "1 and half years") ~ 1.5,
      str_detect(str_to_lower(working_experience), "^1 year and 5 months") ~ 1 +
        5 / 12,
      str_detect(
        str_to_lower(working_experience),
        "^1 year and 6 months"
      ) ~ 1.5,
      str_detect(
        str_to_lower(working_experience),
        "^2 years and 4 months"
      ) ~ 2 + 4 / 12,
      str_detect(
        str_to_lower(working_experience),
        "^2 years and 7 months"
      ) ~ 2 + 7 / 12,
      str_detect(
        str_to_lower(working_experience),
        "^5 years and 6 months"
      ) ~ 5.5,

      # everything else: extract first number
      TRUE ~ parse_number(working_experience)
    )
  ) |>
  # arrange factor level
  mutate(
    year_level = factor(
      year_level,
      levels = c(
        "First Year",
        "Second Year",
        "Third Year",
        "Fourth Year",
        "Fifth Year"
      )
    ),
    employment_status = factor(
      employment_status,
      levels = c(
        "Full-time graduate student",
        "Working full-time graduate student",
        "Working part-time graduate student",
        "Others"
      )
    )
  )


## factor items description
lkrt_statement <-
  read_excel("data/ai-data-labeled.xlsx") |>
  rename(
    "statement" = description
  )


## likert data
lkrt_dta <-
  ai_ms_dta |>
  select(a1:ai_use4) |>
  pivot_longer(
    cols = everything(),
    names_to = "item",
    values_to = "response"
  ) |>
  na.omit() |>
  count(item, response) |>
  group_by(item) |>
  mutate(percent = n / sum(n)) |>
  left_join(lkrt_statement, by = "item") |>
  relocate(c(factor, statement), .before = item) |>
  ungroup() |>
  mutate(
    # normalise brackets and move parenthesised text to new line
    factor = str_replace(factor, "\\s*[（(]", "\n(") |>
      str_replace_all("[）)]", ")"),
    response = factor(
      response,
      levels = c(
        "Strongly Disagree",
        "Disagree",
        "Neutral",
        "Agree",
        "Strongly Agree"
      )
    ),
    pct_lab = str_c(round(percent * 100, 0))
  ) |>
  mutate(response = fct_rev(response))

### plot factor
plot_factor <-
  function(factor_name, stwidth = 40) {
    lkrt_dta |>
      mutate(statement = str_wrap(statement, width = stwidth)) |>
      filter(str_detect(factor, fixed(factor_name))) |>
      ggplot(aes(percent, statement, fill = response)) +
      geom_col(width = 0.6) +
      geom_text(
        aes(label = pct_lab),
        position = position_fill(vjust = 0.5),
        color = "white",
        fontface = "bold",
        size = 4
      ) +
      scale_x_continuous(labels = percent_format()) +
      scale_fill_manual(
        values = c("#dc2f02", "#fe7f2d", "#dda15e", "#e43f6e", "#990033")
      ) +
      guides(
        fill = guide_legend(nrow = 1, label.position = "top", reverse = TRUE)
      ) +
      facet_wrap(~factor) +
      labs(
        fill = NULL,
        x = NULL,
        y = NULL
      ) +
      custom_theme
  }

## data for sem analysis
sem_ai_ms_dta <- ai_ms_dta |>
  mutate(across(
    a1:ai_use4,
    ~ case_match(
      .x,
      "Strongly Disagree" ~ 1,
      "Disagree" ~ 2,
      "Neutral" ~ 3,
      "Agree" ~ 4,
      "Strongly Agree" ~ 5
    )
  )) |>
  select(a1:ai_use4)


## regression (use of ai)
### sociodemo variables: age, sex, year level, employment status, working experience, weekly allowance, internet monthly budget, ai use freqency, ai_use1:ai_use4

ai_ms_dta |> 
  glimpse()

# convert messy peso entries (e.g., "PHP 1,500", "3k", "1000-1500") to numbers
parse_php <- function(x) {
  sapply(x, function(s) {
    if (is.na(s)) return(NA_real_)
    s0 <- tolower(trimws(s))
    if (s0 %in% c("-", "n/a", "na", "")) return(NA_real_)
    # free-text entries handled manually
    if (grepl("^0, i dont", s0)) return(0)
    if (grepl("^300 for mobile data", s0)) return(450)
    if (grepl("^7k weekly", s0)) return(7000)
    if (grepl("^9 thousand", s0)) return(9000)
    if (grepl("^classes every saturday", s0)) return(500)
    if (grepl("^1k-1.5k", s0)) return(1250)
    if (s0 == "6-7k") return(6500)
    t <- gsub("(\\d),\\s*(\\d{3})", "\\1\\2", s0)
    t <- gsub("(\\d)\\.00\\b", "\\1", t)
    t <- gsub("(\\d)\\s*k\\b", "\\1000", t)
    n <- as.numeric(regmatches(t, gregexpr("\\d+(\\.\\d+)?", t))[[1]])
    if (!length(n)) return(NA_real_)
    # ranges -> midpoint
    if (grepl("\\d\\s*(-|to)\\s*\\D*\\d", t)) mean(n[1:2]) else n[1]
  }, USE.NAMES = FALSE)
}

likert_map <- c(
  "Strongly Disagree" = 1,
  "Disagree" = 2,
  "Neutral" = 3,
  "Agree" = 4,
  "Strongly Agree" = 5
)

ai_socio_reg_dta <- ai_ms_dta |>
  filter(!is.na(age) | !is.na(sex)) |> # drop respondent with no data
  transmute(
    age,
    sex = factor(sex, levels = c("Female", "Male")),
    year_level = factor(year_level, ordered = FALSE),
    employment_status = factor(employment_status),
    working_experience = ifelse(
      tolower(trimws(working_experience)) == "none",
      0,
      working_experience_numeric
    ),
    weekly_allowance = parse_php(weekly_allowance),
    # likely monthly (not weekly) amounts (>= 10,000) treated as outliers
    weekly_allowance = ifelse(weekly_allowance >= 10000, NA, weekly_allowance),
    internet_monthly_budget = parse_php(internet_monthly_budget),
    ai_use_freq = factor(
      ai_use_freq,
      levels = c("Rarely", "Sometimes", "Often", "Very often"),
      ordered = TRUE
    ),
    across(ai_use1:ai_use4, ~ unname(likert_map[.x]))
  ) |>
  mutate(
    # sum score of ai use (dependent variable)
    ai_use_sum = rowSums(across(ai_use1:ai_use4)),
    # binary: first year vs higher years
    year_level_bin = factor(
      ifelse(year_level == "First Year", "First Year", "Higher Years"),
      levels = c("First Year", "Higher Years")
    ),
    # binary: full-time student vs other types of employment
    employment_bin = factor(
      ifelse(
        employment_status == "Full-time graduate student",
        "Full-time student",
        "Other employment"
      ),
      levels = c("Full-time student", "Other employment")
    )
  )

ai_socio_reg_dta |> glimpse()

ai_socio_reg_dta |>
  summary()

## multiple linear regression: ai use sum score ~ sociodemographic variables
ai_use_lm <- lm(
  ai_use_sum ~ age + sex + year_level_bin + employment_bin +
    working_experience + weekly_allowance + internet_monthly_budget,
  data = ai_socio_reg_dta
)

summary(ai_use_lm)
confint(ai_use_lm)
car::vif(ai_use_lm)




