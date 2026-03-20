install.packages("tidyverse")
install.packages("scales")
#Load Lib
library(tidyverse)
library(scales)
#Import
internet <- read.csv(
  "API_IT.NET.USER.ZS_DS2_en_csv_v2_21.csv",
  skip = 4
)
head(internet)
dim(internet)
str(internet)

colnames(internet)

internet <- internet %>%
  select(-Indicator.Name, -Indicator.Code)
colnames(internet)

internet <- internet %>%
  select(-X)
colnames(internet)

#Convert into Long
internet_long <- internet %>%
  pivot_longer(
    cols = -c(Country.Name, Country.Code),
    names_to = "Year",
    values_to = "Internet_Users"
  )
head(internet_long)

internet_long$Year <- gsub("X", "", internet_long$Year)
internet_long$Year <- as.numeric(internet_long$Year)
str(internet_long)

#Remove missing
internet_long <- na.omit(internet_long)
internet_long <- internet_long %>%
  filter(Year >= 2000)
summary(internet_long$Year)

internet_long <- internet_long %>%
  filter(Year <= 2023)
summary(internet_long$Year)

n_distinct(internet_long$Country.Name)
mean(internet_long$Internet_Users)
max(internet_long$Internet_Users)

#Graph 1 — Global Internet Growth Over Time
global_trend <- internet_long %>%
  group_by(Year) %>%
  summarise(avg_usage = mean(Internet_Users))

ggplot(global_trend, aes(x = Year, y = avg_usage)) +
  geom_line(color = "blue", size = 1) +
  geom_point() +
  labs(
    title = "Global Internet Usage Growth Over Time",
    x = "Year",
    y = "Average Internet Users (%)"
  )

#Graph 2 — Distribution of Internet Usage
ggplot(internet_long, aes(x = Internet_Users)) +
  geom_histogram(bins = 30) +
  labs(
    title = "Distribution of Internet Usage Across Countries",
    x = "Internet Users (%)",
    y = "Number of Observations"
  )

#Graph 3 — Top 10 Countries (Latest Year)
latest_year <- max(internet_long$Year)

latest_data <- internet_long %>%
  filter(Year == latest_year)

top10 <- latest_data %>%
  arrange(desc(Internet_Users)) %>%
  slice(1:10)

ggplot(top10,
       aes(x = reorder(Country.Name, Internet_Users),
           y = Internet_Users)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 10 Countries by Internet Penetration",
    x = "Country",
    y = "Internet Users (%)"
  )
#Graph 4 — Bottom 10 Countries
bottom10 <- latest_data %>%
  arrange(Internet_Users) %>%
  slice(1:10)

ggplot(bottom10,
       aes(x = reorder(Country.Name, Internet_Users),
           y = Internet_Users)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Countries with Lowest Internet Access",
    x = "Country",
    y = "Internet Users (%)"
  )

#Graph 5 — Internet Growth of Major Countries
major_countries <- c("India","United States","China","Germany","Brazil")

country_trend <- internet_long %>%
  filter(Country.Name %in% major_countries)

ggplot(country_trend,
       aes(x = Year, y = Internet_Users, color = Country.Name)) +
  geom_line(size = 1) +
  labs(
    title = "Internet Growth in Major Countries",
    x = "Year",
    y = "Internet Users (%)",
    color = "Country"
  )

#Graph 6 — Global Internet Usage Bar Chart
year_avg <- internet_long %>%
  group_by(Year) %>%
  summarise(avg_usage = mean(Internet_Users))

ggplot(year_avg,
       aes(x = Year, y = avg_usage)) +
  geom_col() +
  labs(
    title = "Average Global Internet Usage by Year",
    x = "Year",
    y = "Average Internet Users (%)"
  )

#Graph 7 — Countries with Highest Growth
growth_data <- internet_long %>%
  group_by(Country.Name) %>%
  summarise(
    start = min(Internet_Users),
    end = max(Internet_Users),
    growth = end - start
  )
top_growth <- growth_data %>%
  arrange(desc(growth)) %>%
  slice(1:10)

ggplot(top_growth,
       aes(x = reorder(Country.Name, growth), y = growth)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Countries with Highest Internet Growth",
    x = "Country",
    y = "Growth (%)"
  )

#PHASE 3
country_meta <- read.csv(
  "Metadata_Country_API_IT.NET.USER.ZS_DS2_en_csv_v2_21.csv"
)
head(country_meta)
str(country_meta)

country_meta <- country_meta %>%
  select(Country.Code, Region, IncomeGroup)
country_meta <- na.omit(country_meta)

country_meta$Region[country_meta$Region == ""] <- NA
country_meta$IncomeGroup[country_meta$IncomeGroup == ""] <- NA
summary(country_meta)
country_meta <- country_meta %>%
  filter(!is.na(Region), !is.na(IncomeGroup))
unique(country_meta$Region)
unique(country_meta$IncomeGroup)

merged_data <- merge(
  internet_long,
  country_meta,
  by = "Country.Code"
)
head(merged_data)

#Graph 8 — Internet Usage by Region
region_avg <- merged_data %>%
  group_by(Region) %>%
  summarise(avg_usage = mean(Internet_Users))

ggplot(region_avg,
       aes(x = reorder(Region, avg_usage), y = avg_usage)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Average Internet Usage by Region",
    x = "Region",
    y = "Internet Users (%)"
  )

#Graph 9 — Internet Usage by Income Group
income_avg <- merged_data %>%
  group_by(IncomeGroup) %>%
  summarise(avg_usage = mean(Internet_Users))

ggplot(income_avg,
       aes(x = reorder(IncomeGroup, avg_usage), y = avg_usage)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Average Internet Usage by Income Group",
    x = "Income Group",
    y = "Internet Users (%)"
  )

#PHASE 4

latest_year <- max(internet_long$Year)

latest_data <- internet_long %>%
  filter(Year == latest_year)

#Create Digital Divide Categories
latest_data <- latest_data %>%
  mutate(
    Access_Level = case_when(
      Internet_Users >= 80 ~ "High Access",
      Internet_Users >= 40 ~ "Medium Access",
      TRUE ~ "Low Access"
    )
  )

#Count Countries in Each Category
divide_summary <- latest_data %>%
  count(Access_Level)
divide_summary

#Graph 10 - Plot Final Digital Divide Graph
ggplot(divide_summary,
       aes(x = Access_Level, y = n, fill = Access_Level)) +
  geom_col() +
  labs(
    title = "Global Digital Divide Summary",
    x = "Internet Access Level",
    y = "Number of Countries"
  )

starlink <- read.csv("starlink_geoip.csv")

colnames(starlink) <- c(
  "subnet",
  "country",
  "region",
  "city",
  "extra"
)
head(starlink)
starlink <- starlink %>%
  select(-extra)
str(starlink)

unique(starlink$country)
length(unique(starlink$country))
starlink_country <- starlink %>%
  count(country)
head(starlink_country)

#Graph 11 — Starlink Presence by Country(Top 15)
top_starlink <- starlink_country %>%
  arrange(desc(n)) %>%
  slice(1:15)

ggplot(top_starlink,
       aes(x = reorder(country, n), y = n)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top Countries with Starlink Network Presence",
    x = "Country",
    y = "Number of Starlink IP Blocks"
  )

#Final Graph — Global Digital Divide Categories
latest_year <- max(internet_long$Year)

latest_data <- internet_long %>%
  filter(Year == latest_year)

latest_data <- latest_data %>%
  mutate(
    Access_Level = case_when(
      Internet_Users >= 80 ~ "High Access",
      Internet_Users >= 40 ~ "Medium Access",
      TRUE ~ "Low Access"
    )
  )
divide_summary <- latest_data %>%
  count(Access_Level)

ggplot(divide_summary,
       aes(x = "", y = n, fill = Access_Level)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  labs(
    title = "Global Digital Divide Distribution"
  )
length(unique(starlink$country))

#StarLink data
starlink_countries <- unique(starlink$country)
internet_starlink <- latest_data %>%
  mutate(
    Starlink = ifelse(Country.Code %in% starlink_countries,
                      "Starlink Present",
                      "No Starlink")
  )

starlink_compare <- internet_starlink %>%
  group_by(Starlink) %>%
  summarise(avg_usage = mean(Internet_Users))

ggplot(starlink_compare,
       aes(x = Starlink, y = avg_usage, fill = Starlink)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(avg_usage,1)), vjust = -0.5) +
  labs(
    title = "Average Internet Usage: Starlink vs Non-Starlink Countries",
    x = "Starlink Presence",
    y = "Average Internet Users (%)"
  ) +
  theme_minimal()

#Starlink Infrastructure by Region
install.packages("countrycode")
library(countrycode)
starlink$Country.Code <- countrycode(
  starlink$country,
  origin = "iso2c",
  destination = "iso3c"
)
starlink_countries <- unique(starlink$Country.Code)
starlink_region_data <- merged_data %>%
  filter(Country.Code %in% starlink_countries)
starlink_region <- starlink_region_data %>%
  group_by(Region) %>%
  summarise(count = n_distinct(Country.Code))
ggplot(starlink_region,
       aes(x = reorder(Region, count), y = count, fill = Region)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Starlink Presence by Region",
    x = "Region",
    y = "Number of Countries with Starlink"
  ) +
  theme_minimal()

#Low Internet countries
low_internet <- latest_data %>%
  filter(Internet_Users < 40)
ggplot(low_internet,
       aes(reorder(Country.Name, Internet_Users), Internet_Users)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Countries With Low Internet Connectivity",
    x = "Country",
    y = "Internet Users (%)"
  )
