library(tidyverse)
library(imbalance)

data1 <- read.csv("~/Desktop/CSCI_5523/2024_US_County_Level_Presidential_Results.csv")
data2 <- read.csv("~/Desktop/CSCI_5523/output.csv")
data3 <- read.csv("~/Desktop/CSCI_5523/testing.csv")

data1 <- data1 %>%
  mutate(party = if_else(votes_dem > votes_gop, "Democrat", "Republican")) %>%
  select(county_fips, party) %>%
  rename(FIPS = county_fips) %>%
  inner_join(data3, by = "FIPS") %>%
  select(!c(STATE, ST_ABBR, COUNTY, LOCATION)) %>%
  na.omit()

data2 <- data2 %>%
  mutate(party = if_else(DEMOCRAT > REPUBLICAN, "Democrat", "Republican")) %>%
  select(!c(STATE, ST_ABBR, COUNTY, LOCATION, DEMOCRAT, REPUBLICAN, OTHER, POPCHANGE))

data <- bind_rows(data1, data2)

flip2020 <- data %>%
  filter(Year %in% c(2016, 2020)) %>%
  mutate(Year = if_else(Year == 2016, "prev", "curr")) %>%
  group_by(FIPS) %>%
  mutate(flip = if_else(length(unique(party)) == 2, "Yes", "No")) %>%
  arrange(FIPS, desc(Year)) %>%
  summarise(
    flip = first(flip),
    FIPS = first(FIPS),
    across(
      where(is.numeric),
      ~ .[Year == "curr"] - .[Year == "prev"],
      .names = "diff_{.col}"
    )
  ) %>%
  na.omit() %>%
  ungroup()

flip2024 <- data %>%
  filter(Year %in% c(2020, 2022)) %>%
  mutate(Year = if_else(Year == 2020, "prev", "curr")) %>%
  group_by(FIPS) %>%
  mutate(flip = if_else(length(unique(party)) == 2, "Yes", "No")) %>%
  arrange(FIPS, desc(Year)) %>%
  summarise(
    flip = first(flip),
    FIPS = first(FIPS),
    across(
      where(is.numeric),
      ~ .[Year == "curr"] - .[Year == "prev"],
      .names = "diff_{.col}"
    )
  ) %>%
  na.omit() %>%
  ungroup()

#num_to_sample <- sum(flip2020$flip == "No") - sum(flip2020$flip == "Yes")

#oversample <- flip2020[flip2020$flip == "Yes", ] %>% slice_sample(n = num_to_sample, replace = TRUE)

flip2020 <- oversample(as.data.frame(flip2020), ratio = 0.5, method = "SMOTE", classAttr = "flip")

write.csv(flip2020, "~/Desktop/CSCI_5523/flip2020.csv")
write.csv(flip2024, "~/Desktop/CSCI_5523/flip2024.csv")
