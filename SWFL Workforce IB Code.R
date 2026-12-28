install.packages("tidyverse")
library(tidyverse)

setwd("~/Library/CloudStorage/OneDrive-FloridaGulfCoastUniversity/Shannon, John's files - State of SWFL Workforce")

qwi <- read.csv ("qwi_extract1.csv")

#########################Clean Data#############################

swfl <- qwi %>%
  filter(geography %in% c("12015", "12021", "12071"))

fl <- qwi %>%
  filter(geography == "12")


##################Average Quarterly Employment##################

#SWFL
swfl_qtr <- swfl %>%
  group_by(year, quarter, agegrp) %>%
  summarise(
    Emp = sum(Emp, na.rm = TRUE),
    .groups = "drop"
  )
         

swfl_annual <- swfl_qtr %>%
  group_by(year, agegrp) %>%
  summarise(
    Emp = mean(Emp, na.rm = TRUE),
    .groups = "drop"
  )

swfl_share <- swfl_annual %>%
  group_by(year) %>%
  summarise(
    emp_19_24 = sum(Emp[agegrp %in% c("A02","A03")]),
    emp_19_64 = sum(Emp[agegrp %in%
                          c("A02","A03","A04","A05","A06","A07")]),
    share = 100 * emp_19_24 / emp_19_64,
    .groups = "drop"
  ) %>%
  mutate(region = "Southwest Florida")


#Florida

fl_qtr <- qwi %>%
  filter(geography == "12") %>%
  group_by(year, quarter, agegrp) %>%
  summarise(
    Emp = sum(Emp, na.rm = TRUE),
    .groups = "drop"
  )

fl_annual <- fl_qtr %>%
  group_by(year, agegrp) %>%
  summarise(
    Emp = mean(Emp, na.rm = TRUE),
    .groups = "drop"
  )

fl_share <- fl_annual %>%
  group_by(year) %>%
  summarise(
    emp_19_24 = sum(Emp[agegrp %in% c("A02","A03")]),
    emp_19_64 = sum(Emp[agegrp %in%
                          c("A02","A03","A04","A05","A06","A07")]),
    share = 100 * emp_19_24 / emp_19_64,
    .groups = "drop"
  ) %>%
  mutate(region = "Florida")

# Combine
employment_share <- bind_rows(swfl_share, fl_share)

employment_share



  