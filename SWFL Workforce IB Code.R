################################################################################
# SWFL Workforce Issue Brief, Part 3: younger workers in Southwest Florida
#
# This script does all of the data analysis for the brief and saves the numbers
# behind every table and figure as CSV files in the "output" folder.
#
#   Section  Brief page  Output                                     Source
#   -------  ----------  -----------------------------------------  -------------
#   2        Page 2      Figures 1-2: employed 19-24 and 25-54      ACS (IPUMS)
#                        as a share of total population
#   3        Page 3      Table 1: gender, race, education, school   ACS (IPUMS)
#   4        Page 4      Figure 3, Table 2: labor force             ACS (IPUMS)
#                        participation by gender
#   5        Page 5      Table 3: jobs, hires, separations,         QWI (Census)
#                        turnover, earnings
#   6        Page 6      Table 4: industries                        QWI (Census)
#   7        Page 7      Figure 4: ages 25-64 per person 65+        Woods & Poole
#   8        (none)      Checks against Part 2 and between sources
#
# DEFINITIONS USED EVERYWHERE
#   - SWFL = Charlotte (12015), Collier (12021) and Lee (12071) counties.
#   - Florida INCLUDES SWFL, and the U.S. INCLUDES Florida.
#   - Young workers = ages 19 to 24. Prime age = ages 25 to 54, INCLUDING 54.
#   - Pages 2 and 3 count employed people only (EMPSTAT == 1).
#   - Page 4 needs everyone in the age group, working or not, because a
#     participation rate divides the labor force by the whole group.
#   - ACS and Woods & Poole count people. QWI counts jobs, so a person with two
#     jobs counts twice, and QWI leaves out federal and self-employed workers.
#
# The raw data files are licensed or very large, so they are NOT on GitHub.
# The script needs these files in the project folder:
#   qwi_extract_dec_2026.csv
#   usa_00015.xml and usa_00015.dat.gz   (IPUMS, Florida)
#   usa_00017.xml and usa_00017.dat.gz   (IPUMS, U.S.)
################################################################################


################################# 1. SETUP #####################################

# Run this line once if a package is missing:
# install.packages(c("tidyverse", "ipumsr"))
library(tidyverse)
library(ipumsr)

# Folder locations. Change these two paths to run the script on another computer.
onedrive <- "~/Library/CloudStorage/OneDrive-FloridaGulfCoastUniversity"

setwd(file.path(onedrive, "Shannon, John's files - State of SWFL Workforce",
                "SWFL Workforce IB (Part 3)"))

wp_folder <- file.path(onedrive, "Shannon, John's files - woods-poole",
                       "WP_Download_2026", "US_Complete_2026", "Demographic Data",
                       "Demographic Data by Geography")

# "output" holds the CSV files for the brief. "data_intermediate" holds a saved
# summary of the large U.S. file, and stays off GitHub.
dir.create("output", showWarnings = FALSE)
dir.create("data_intermediate", showWarnings = FALSE)

# Years shown in the single-year tables
acs_table_year <- 2024   # Tables 1 and 2: 2024 5-year ACS (surveys from 2020-2024)
qwi_table_year <- 2024   # Table 4: latest year in the approved outline

# Geography codes and the order regions appear in every output
swfl_counties <- c("12015", "12021", "12071")   # QWI: state + county code
swfl_countyfip <- c(15, 21, 71)                 # IPUMS: county code only
region_order <- c("Southwest Florida", "Florida", "United States")


########################## 2. ACS: LOAD AND SUMMARIZE ##########################

# Each ACS 5-year sample pools five years of surveys. YEAR is the LAST year, so
# 2024 means 2020-2024. Neighboring years share most of their responses, so small
# year-to-year moves should not be read as real change.

# The U.S. file has over 100 million rows, too many to hold in memory. Instead of
# keeping every person, this function adds up the person weights (PERWT) for each
# combination of the characteristics we need. Every ACS number in the brief can
# then be calculated from these much smaller totals.
summarize_people <- function(people) {
  people %>%
    mutate(across(everything(), as.numeric)) %>%   # drop IPUMS value labels
    mutate(
      age_group = case_when(
        AGE <= 18 ~ "0-18",
        AGE <= 24 ~ "19-24",
        AGE <= 54 ~ "25-54",     # includes 54 (Part 2 used AGE < 54 in places)
        AGE <= 64 ~ "55-64",
        TRUE      ~ "65+"
      ),
      gender = if_else(SEX == 1, "Male", "Female"),
      # Same race and ethnicity groups as Part 2
      race_eth = case_when(
        HISPAN %in% 1:4          ~ "Hispanic or Latino of any race",
        HISPAN == 0 & RACE == 1  ~ "White, non-Hispanic",
        HISPAN == 0 & RACE == 2  ~ "Black, non-Hispanic",
        TRUE                     ~ "All other races"
      ),
      # EDUCD is the detailed code, which separates degrees from years of college
      education = case_when(
        EDUCD <= 61             ~ "Less than high school",
        EDUCD %in% 62:64        ~ "High school diploma or GED",
        EDUCD %in% 65:80        ~ "Some college, no degree",
        EDUCD %in% 81:83        ~ "Associate degree",
        EDUCD %in% c(90, 100)   ~ "Some college, no degree",
        EDUCD == 101            ~ "Bachelor's degree",
        EDUCD %in% 110:116      ~ "Graduate or professional degree",
        TRUE                    ~ "Unknown"
      ),
      school = case_when(
        SCHOOL == 2 ~ "Enrolled in school",
        SCHOOL == 1 ~ "Not enrolled in school",
        TRUE        ~ "Unknown"
      )
    ) %>%
    group_by(year = YEAR, age_group, gender, race_eth, education, school,
             EMPSTAT) %>%
    summarise(
      people = sum(PERWT),     # weighted: estimated number of people
      sample_n = n(),          # unweighted: survey responses behind the estimate
      .groups = "drop"
    )
}

acs_variables <- c("YEAR", "PERWT", "SEX", "AGE", "RACE", "HISPAN", "SCHOOL",
                   "EDUCD", "EMPSTAT")

# --- Florida and SWFL (extract 15, which has county codes) ---
fl_people <- read_ipums_micro(
  read_ipums_ddi("usa_00015.xml"),
  vars = all_of(c(acs_variables, "COUNTYFIP")),
  verbose = FALSE
)

# Florida keeps every row, so it includes the three SWFL counties
acs_florida <- summarize_people(fl_people) %>%
  mutate(region = "Florida")

acs_swfl <- fl_people %>%
  filter(COUNTYFIP %in% swfl_countyfip) %>%
  summarize_people() %>%
  mutate(region = "Southwest Florida")

rm(fl_people)

# --- United States (extract 17) ---
# This step reads one million rows at a time and takes several minutes. The result
# is saved, so later runs skip it unless the IPUMS file is newer than the summary.
us_data_file <- "usa_00017.dat.gz"
us_summary_file <- "data_intermediate/acs_us_summary.rds"

if (!file.exists(us_summary_file) ||
    file.mtime(us_summary_file) < file.mtime(us_data_file)) {

  acs_us <- read_ipums_micro_chunked(
    read_ipums_ddi("usa_00017.xml"),
    callback = IpumsDataFrameCallback$new(function(chunk, position) {
      summarize_people(chunk)
    }),
    chunk_size = 1000000,
    vars = all_of(acs_variables),
    verbose = FALSE
  ) %>%
    # The same group can appear in many chunks, so add the pieces together
    group_by(year, age_group, gender, race_eth, education, school, EMPSTAT) %>%
    summarise(people = sum(people), sample_n = sum(sample_n), .groups = "drop")

  saveRDS(acs_us, us_summary_file)
}

# The U.S. file covers every state, so it includes Florida
acs_us <- readRDS(us_summary_file) %>%
  mutate(region = "United States")

# --- One table for all three regions ---
acs <- bind_rows(acs_swfl, acs_florida, acs_us) %>%
  mutate(
    region = factor(region, levels = region_order),
    employed = EMPSTAT == 1,
    in_labor_force = EMPSTAT %in% c(1, 2)   # employed or unemployed
  )

# Label for the five survey years behind each sample, for figure notes
survey_years <- function(year) paste0(year - 4, "-", year)


##### Page 2, Figures 1 and 2: employed people as a share of total population ###

# Numerator: employed people in the age group.
# Denominator: ALL people of ALL ages in the region, as in Part 2.
employed_share <- acs %>%
  group_by(region, year) %>%
  mutate(total_population = sum(people)) %>%
  filter(employed, age_group %in% c("19-24", "25-54")) %>%
  group_by(region, year, age_group, total_population) %>%
  summarise(employed_people = sum(people), sample_n = sum(sample_n),
            .groups = "drop") %>%
  mutate(
    share_of_population_pct = 100 * employed_people / total_population,
    survey_years = survey_years(year)
  ) %>%
  select(region, year, survey_years, age_group, employed_people,
         total_population, share_of_population_pct, sample_n) %>%
  arrange(region, year)

employed_share %>%
  filter(age_group == "19-24") %>%
  write_csv("output/fig1_employed_19_24_share_of_population.csv")

employed_share %>%
  filter(age_group == "25-54") %>%
  write_csv("output/fig2_employed_25_54_share_of_population.csv")


################### 3. PAGE 3, TABLE 1: DEMOGRAPHICS (ACS) #####################

# Row order for the table
category_order <- c(
  "Male", "Female",
  "White, non-Hispanic", "Hispanic or Latino of any race",
  "Black, non-Hispanic", "All other races",
  "Less than high school", "High school diploma or GED",
  "Some college, no degree", "Associate degree", "Bachelor's degree",
  "Graduate or professional degree",
  "Enrolled in school", "Not enrolled in school", "Unknown"
)

# Employed people only. Within each region, year, age group and characteristic,
# the shares add to 100 percent.
demographics <- acs %>%
  filter(employed, age_group %in% c("19-24", "25-54")) %>%
  pivot_longer(c(gender, race_eth, education, school),
               names_to = "characteristic", values_to = "category") %>%
  group_by(region, year, age_group, characteristic, category) %>%
  summarise(employed_people = sum(people), sample_n = sum(sample_n),
            .groups = "drop_last") %>%
  mutate(share_pct = 100 * employed_people / sum(employed_people)) %>%
  ungroup() %>%
  mutate(
    characteristic = factor(
      characteristic,
      levels = c("gender", "race_eth", "education", "school"),
      labels = c("Gender", "Race and ethnicity", "Education", "School enrollment")
    ),
    category = factor(category, levels = category_order)
  ) %>%
  arrange(year, region, age_group, characteristic, category)

# Every year, region and age group, with counts and sample sizes
write_csv(demographics, "output/table1_demographics_all_years.csv")

# Table 1 as it will appear in the brief: 19-24 in all three regions, plus 25-54
# in SWFL as the benchmark
table1 <- demographics %>%
  filter(year == acs_table_year,
         age_group == "19-24" | region == "Southwest Florida") %>%
  mutate(column = case_when(
    age_group == "25-54"          ~ "swfl_25_54_pct",
    region == "Southwest Florida" ~ "swfl_19_24_pct",
    region == "Florida"           ~ "florida_19_24_pct",
    TRUE                          ~ "us_19_24_pct"
  )) %>%
  select(year, characteristic, category, column, share_pct) %>%
  pivot_wider(names_from = column, values_from = share_pct, values_fill = 0) %>%
  select(year, characteristic, category, swfl_19_24_pct, florida_19_24_pct,
         us_19_24_pct, swfl_25_54_pct) %>%
  # Survey responses behind the SWFL 19-24 column. Treat rows with few responses
  # (under about 100) with caution.
  left_join(
    demographics %>%
      filter(region == "Southwest Florida", age_group == "19-24") %>%
      select(year, characteristic, category, swfl_19_24_sample_n = sample_n),
    by = c("year", "characteristic", "category")
  ) %>%
  arrange(characteristic, category)

write_csv(table1, "output/table1_demographics.csv")


########### 4. PAGE 4: LABOR FORCE PARTICIPATION BY GENDER (ACS) ###############

# Participation rate = (employed + unemployed) / everyone in the age group.
# This is the one ACS section that does NOT limit the data to employed people.
participation_by_gender <- acs %>%
  filter(age_group %in% c("19-24", "25-54")) %>%
  group_by(region, year, age_group, gender) %>%
  summarise(
    labor_force = sum(people[in_labor_force]),
    population = sum(people),
    sample_n = sum(sample_n),
    .groups = "drop"
  )

# Add a row for both genders together
participation <- participation_by_gender %>%
  group_by(region, year, age_group) %>%
  summarise(across(c(labor_force, population, sample_n), sum),
            .groups = "drop") %>%
  mutate(gender = "Total") %>%
  bind_rows(participation_by_gender) %>%
  mutate(
    gender = factor(gender, levels = c("Male", "Female", "Total")),
    participation_rate_pct = 100 * labor_force / population,
    survey_years = survey_years(year)
  ) %>%
  select(region, year, survey_years, age_group, gender, labor_force, population,
         participation_rate_pct, sample_n) %>%
  arrange(region, year, age_group, gender)

# Every year, region and age group
write_csv(participation, "output/labor_force_participation_all_years.csv")

# Figure 3: men and women ages 19-24 in SWFL over time
participation %>%
  filter(region == "Southwest Florida", age_group == "19-24",
         gender != "Total") %>%
  write_csv("output/fig3_participation_19_24_swfl_by_gender.csv")

# Table 2: latest rates by gender for both age groups in all three regions
participation %>%
  filter(year == acs_table_year) %>%
  select(year, age_group, gender, region, participation_rate_pct) %>%
  pivot_wider(names_from = region, values_from = participation_rate_pct) %>%
  arrange(age_group, gender) %>%
  rename(swfl_pct = `Southwest Florida`, florida_pct = Florida,
         us_pct = `United States`) %>%
  write_csv("output/table2_labor_force_participation.csv")


################ 5. PAGE 5, TABLE 3: JOBS, TURNOVER, EARNINGS (QWI) ############

# QWI covers private employers plus state and local government.
qwi_raw <- read_csv(
  "qwi_extract_dec_2026.csv",
  col_types = cols(.default = col_guess(), geography = col_character(),
                   industry = col_character(), agegrp = col_character()),
  show_col_types = FALSE
)

# IMPORTANT: the file holds totals AND the pieces that make up those totals.
#   sex: 0 = both, 1 = male, 2 = female
#   industry: "00" = all industries, other codes = one industry
# Adding every row counts each job four times. Keeping sex == 0 here, and choosing
# industry in each section below, counts each job once.
qwi <- qwi_raw %>%
  filter(sex == 0) %>%
  mutate(
    region = if_else(geography == "12", "Florida", "Southwest Florida"),
    region = factor(region, levels = region_order[1:2]),
    # QWI age codes. The extract has ages 19-64 only.
    age_group = case_when(
      agegrp %in% c("A02", "A03")        ~ "19-24",   # 19-21 and 22-24
      agegrp %in% c("A04", "A05", "A06") ~ "25-54",   # 25-34, 35-44 and 45-54
      agegrp == "A07"                    ~ "55-64"
    )
  )

# Stop here if the geography or age codes are not what this script expects
stopifnot(
  setequal(qwi$geography, c("12", swfl_counties)),
  !any(is.na(qwi$age_group))
)

# Step 1: combine counties and ages WITHIN each quarter.
#   Counts (jobs, hires, separations) are added.
#   Earnings are averages, so they are weighted by the workers behind them:
#     EarnS (all stable workers) by EmpS; EarnHirNS (new stable hires) by HirNS.
#   Turnover is recalculated from its parts, using the Census formula:
#     (stable hires + stable separations) / (2 x stable jobs)
# Blank cells are not removed, so a quarter with a missing piece shows as NA
# instead of a number that is too low.
summarize_quarter <- function(df) {
  df %>%
    summarise(
      jobs = sum(Emp),
      hires = sum(HirA),
      separations = sum(Sep),
      turnover_pct = 100 * sum(HirAS + SepSnx) / (2 * sum(EmpS)),
      monthly_earnings = sum(EarnS * EmpS) / sum(EmpS),
      new_hire_monthly_earnings = sum(EarnHirNS * HirNS) / sum(HirNS),
      .groups = "drop"
    )
}

qwi_totals <- qwi %>% filter(industry == "00")

qwi_quarterly <- bind_rows(
  qwi_totals %>%
    group_by(region, year, quarter, age_group) %>%
    summarize_quarter(),
  # Ages 19-64 together, used as the denominator for shares
  qwi_totals %>%
    mutate(age_group = "19-64") %>%
    group_by(region, year, quarter, age_group) %>%
    summarize_quarter()
)

# Step 2: average the quarters within each year. Quarters are averaged, not added,
# because the same job appears in every quarter it lasts. Hires and separations
# are therefore the average number PER QUARTER.
#
# The newest quarters are incomplete: 2026 has one quarter, and turnover ends in
# 2025 Q3. The *_quarters columns show how many quarters each average uses.
qwi_measures <- c("jobs", "hires", "separations", "turnover_pct",
                  "monthly_earnings", "new_hire_monthly_earnings")

qwi_annual <- qwi_quarterly %>%
  group_by(region, year, age_group) %>%
  summarise(
    across(all_of(qwi_measures), ~ sum(!is.na(.x)), .names = "{.col}_quarters"),
    across(all_of(qwi_measures), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(across(all_of(qwi_measures), ~ if_else(is.nan(.x), NA_real_, .x)))

# Each age group's share of jobs, hires and separations among ages 19-64
qwi_shares <- qwi_annual %>%
  group_by(region, year) %>%
  mutate(
    share_of_jobs_pct = 100 * jobs / jobs[age_group == "19-64"],
    share_of_hires_pct = 100 * hires / hires[age_group == "19-64"],
    share_of_separations_pct =
      100 * separations / separations[age_group == "19-64"]
  ) %>%
  ungroup() %>%
  mutate(
    partial_year = if_any(ends_with("_quarters"), ~ .x < 4)
  ) %>%
  select(region, year, age_group, partial_year, jobs, hires, separations,
         share_of_jobs_pct, share_of_hires_pct, share_of_separations_pct,
         turnover_pct, monthly_earnings, new_hire_monthly_earnings,
         ends_with("_quarters")) %>%
  arrange(region, year, age_group)

# Every age group and year, including the partial years
write_csv(qwi_shares, "output/qwi_jobs_turnover_earnings_all_years.csv")

# Table 3: complete years only. Shares are for ages 19-24. Turnover and earnings
# are shown for 19-24 and 25-54. Earnings are NOT adjusted for inflation.
table3 <- qwi_shares %>%
  filter(!partial_year, age_group %in% c("19-24", "25-54")) %>%
  mutate(age_group = str_replace(age_group, "-", "_")) %>%
  select(region, year, age_group, share_of_jobs_pct, share_of_hires_pct,
         share_of_separations_pct, turnover_pct, monthly_earnings) %>%
  pivot_wider(names_from = age_group,
              values_from = c(share_of_jobs_pct, share_of_hires_pct,
                              share_of_separations_pct, turnover_pct,
                              monthly_earnings)) %>%
  select(region, year, share_of_jobs_pct_19_24, share_of_hires_pct_19_24,
         share_of_separations_pct_19_24, turnover_pct_19_24, turnover_pct_25_54,
         monthly_earnings_19_24, monthly_earnings_25_54)

write_csv(table3, "output/table3_jobs_turnover_earnings.csv")


##################### 6. PAGE 6, TABLE 4: INDUSTRIES (QWI) #####################

industry_names <- c(
  "11"    = "Agriculture, Forestry, Fishing, and Hunting",
  "21"    = "Mining, Quarrying, and Oil and Gas Extraction",
  "22"    = "Utilities",
  "23"    = "Construction",
  "31-33" = "Manufacturing",
  "42"    = "Wholesale Trade",
  "44-45" = "Retail Trade",
  "48-49" = "Transportation and Warehousing",
  "51"    = "Information",
  "52"    = "Finance and Insurance",
  "53"    = "Real Estate and Rental and Leasing",
  "54"    = "Professional, Scientific, and Technical Services",
  "55"    = "Management of Companies and Enterprises",
  "56"    = "Administrative and Support and Waste Management and Remediation Services",
  "61"    = "Educational Services",
  "62"    = "Health Care and Social Assistance",
  "71"    = "Arts, Entertainment, and Recreation",
  "72"    = "Accommodation and Food Services",
  "81"    = "Other Services, Except Public Administration",
  "92"    = "Public Administration"
)

# Average jobs per quarter by industry and age group. Census hides some small
# county cells (status flag sEmp == 5). Those are UNKNOWN, not zero:
#   jobs           = NA whenever any piece of the total is hidden
#   jobs_published = the visible pieces only, so it is a minimum
industry_jobs <- qwi %>%
  filter(industry != "00") %>%
  group_by(region, year, quarter, industry, age_group) %>%
  summarise(jobs = sum(Emp), jobs_published = sum(Emp, na.rm = TRUE),
            hidden_cells = sum(sEmp == 5), .groups = "drop") %>%
  group_by(region, year, industry, age_group) %>%
  summarise(jobs = mean(jobs), jobs_published = mean(jobs_published),
            hidden_cells = sum(hidden_cells), quarters = n(), .groups = "drop")

industries <- industry_jobs %>%
  group_by(region, year, industry) %>%
  summarise(
    industry_name = industry_names[first(industry)],
    jobs_19_64 = sum(jobs),
    jobs_19_24 = jobs[age_group == "19-24"],
    jobs_55_64 = jobs[age_group == "55-64"],
    jobs_19_64_published = sum(jobs_published),
    hidden_cells = sum(hidden_cells),
    partial_year = first(quarters) < 4,
    .groups = "drop"
  ) %>%
  mutate(
    share_19_24_pct = 100 * jobs_19_24 / jobs_19_64,
    share_55_64_pct = 100 * jobs_55_64 / jobs_19_64,
    # Below 100 means fewer young workers than workers nearing retirement
    young_per_100_near_retirees = 100 * jobs_19_24 / jobs_55_64,
    job_gap = jobs_19_24 - jobs_55_64,
    note = if_else(hidden_cells > 0,
                   "Some county data withheld by Census; totals not shown", "")
  ) %>%
  select(region, year, industry, industry_name, jobs_19_64, share_19_24_pct,
         share_55_64_pct, young_per_100_near_retirees, jobs_19_24, jobs_55_64,
         job_gap, jobs_19_64_published, hidden_cells, partial_year, note)

stopifnot(!any(is.na(industries$industry_name)))

# Every year, for both regions
write_csv(industries, "output/industries_all_years.csv")

# Table 4: widest gap first, meaning the fewest young workers per 100 workers
# nearing retirement. Industries with withheld data go to the bottom.
industries %>%
  filter(year == qwi_table_year) %>%
  arrange(region, young_per_100_near_retirees) %>%
  select(-partial_year) %>%
  write_csv("output/table4_industries.csv")


########## 7. PAGE 7, FIGURE 4: AGES 25-64 PER PERSON 65+ (WOODS & POOLE) ######

# Woods & Poole 2026 edition. Data through 2024 are historical (from Census), and
# 2025 onward are Woods & Poole projections. Cite Woods & Poole in the brief.
#
# The files list both five-year age groups and single ages. This function reads
# only the five-year groups, so nobody is counted twice.
read_woods_poole <- function(file, region) {
  lines <- readLines(file.path(wp_folder, file), warn = FALSE)

  # Line 3 has the years. The age rows we need come right after it.
  years <- scan(text = lines[3], what = "", sep = ",", quiet = TRUE)[-1]

  age_total <- function(age_labels) {
    row_labels <- paste0("TOTAL POPULATION AGE ", age_labels, " (in thousands)")
    rows <- lines[trimws(str_extract(lines, '(?<=^")[^"]*')) %in% row_labels]
    stopifnot(length(rows) == length(age_labels))   # each group found exactly once
    values <- read.csv(text = rows, header = FALSE, na.strings = "n.a.")[, -1]
    colSums(values)
  }

  five_year_labels <- function(first_ages) {
    paste(first_ages, "to", first_ages + 4, "YEARS")
  }

  tibble(
    region = region,
    year = as.integer(years),
    age_25_64 = age_total(five_year_labels(seq(25, 60, by = 5))),
    age_65_plus = age_total(c(five_year_labels(seq(65, 80, by = 5)),
                              "85 YEARS and OVER"))
  )
}

woods_poole <- bind_rows(
  read_woods_poole("FL/DM512015.CSV", "Southwest Florida"),   # Charlotte
  read_woods_poole("FL/DM512021.CSV", "Southwest Florida"),   # Collier
  read_woods_poole("FL/DM512071.CSV", "Southwest Florida"),   # Lee
  read_woods_poole("US/DM312000.CSV", "Florida"),
  read_woods_poole("US/DM100000.CSV", "United States")
) %>%
  # Add the three counties FIRST, then divide. Averaging three county ratios would
  # give small Charlotte the same say as Lee.
  group_by(region = factor(region, levels = region_order), year) %>%
  summarise(across(c(age_25_64, age_65_plus), sum), .groups = "drop") %>%
  mutate(
    people_25_64_per_person_65_plus = age_25_64 / age_65_plus,
    data_type = if_else(year >= 2025, "Projected", "Historical")
  ) %>%
  filter(!is.na(people_25_64_per_person_65_plus))   # 1969 has no age detail

# Only the calculated ratio is saved. The population counts belong to the licensed
# Woods & Poole files, so they stay out of this folder and off GitHub.
woods_poole %>%
  select(region, year, data_type, people_25_64_per_person_65_plus) %>%
  write_csv("output/fig4_working_age_per_older_resident.csv")


################################## 8. CHECKS ###################################

# Part 2 published these counts of employed people ages 55-64 (2023 5-year ACS).
# Matching them shows that the new extracts, county codes and weights are right.
part2_check <- acs %>%
  filter(year == 2023, age_group == "55-64", employed) %>%
  group_by(region) %>%
  summarise(calculated = sum(people)) %>%
  mutate(
    check = "Employed ages 55-64, 2023 (Part 2)",
    expected = case_when(
      region == "Southwest Florida" ~ 118744,
      region == "Florida"           ~ 1858652,
      region == "United States"     ~ 27164432
    )
  )

# The recalculated turnover rate should match the rate Census publishes. Census
# publishes it for one age group at a time, so compare Florida ages 55-64. Each
# quarter should agree after rounding, so this counts the quarters that match.
turnover_check <- qwi_quarterly %>%
  filter(region == "Florida", age_group == "55-64", !is.na(turnover_pct)) %>%
  left_join(qwi_totals %>%
              filter(geography == "12", agegrp == "A07") %>%
              select(year, quarter, TurnOvrS),
            by = c("year", "quarter")) %>%
  summarise(region = first(region),
            calculated = sum(abs(turnover_pct - 100 * TurnOvrS) < 0.051),
            expected = n()) %>%
  mutate(check = "Quarters where turnover matches Census, ages 55-64")

# Adding the 20 industries should give the all-industries total. Small differences
# are normal because Census adds noise to protect privacy.
industry_check <- industries %>%
  filter(region == "Florida", year == qwi_table_year) %>%
  summarise(region = first(region), calculated = sum(jobs_19_64)) %>%
  mutate(check = "Jobs ages 19-64, 2024: sum of industries vs. total",
         expected = qwi_annual$jobs[qwi_annual$region == "Florida" &
                                      qwi_annual$year == qwi_table_year &
                                      qwi_annual$age_group == "19-64"])

checks <- bind_rows(part2_check, turnover_check, industry_check) %>%
  mutate(passed = abs(calculated / expected - 1) < 0.001) %>%
  select(check, region, calculated, expected, passed)

write_csv(checks, "output/checks.csv")
print(checks)

if (!all(checks$passed)) warning("At least one check failed. See output/checks.csv")
