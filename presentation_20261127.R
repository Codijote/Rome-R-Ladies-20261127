# Tidytuesday -------------------------------------------------------------

# https://github.com/rfordatascience/tidytuesday/blob/main/data/2026/2026-09-29/readme.md

# Moto and goal -----------------------------------------------------------

# Knowledge without practice is useless, practice without knowledge is dangerous.
# The journey is the reward.
# Das Web ist das Ziel.
#                       Confucius

# Obtain insight from the data and compare my desired city in the regional and global context

# 1 Packages setup ----------------------------------------------------------

packages <- c(
  "dplyr",
  "forcats",
  "ggplot2",
  "ggthemes",
  "janitor",
  "patchwork",
  "tidyr",
  "tree",
  "VIM")

if (!require(pacman)) install.packages("pacman", dependencies = TRUE)

pacman::p_load(char = packages)
rm(packages)

# 2 Data load -------------------------------------------------------------

rawdata <- readr::read_csv(
  'https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-09-29/health.csv',
  col_names = c(
    "ID", "City", "Country", "Area", "Population", "WB_Income_Gr", "Region",
    "Hospitals_2024", "Pharm_2024", "Hops_Km2_2024", "Pharm_Km2_2024", "Hosp_pc_2025", "Pharm_pc_2025", "Pop_1_Km_Hosp", "Pop_1_Km_Pharm", "Share_Pop_1_Km_Hosp", "Share_Pop_1_Km_Pharm"
  ),
  skip = 1,
  col_types = c("cccnnffnnnnnnnnnn")
  )

str(rawdata)

## 2.1 Data check ----------------------------------------------------------

summary(rawdata)

mice::md.pattern(
  rawdata,
  rotate.names = TRUE
  )

data <- rawdata |> 
  filter_out(
    is.na(WB_Income_Gr)
  )
rm(rawdata)

# 3. EDA. Exploratory Data Analysis ---------------------------------------

{
  print("Number of countries per region")
data |> 
  summarise(
    countries = n_distinct(Country),
    .by = Region
  ) |> 
arrange(desc(countries)) |> 
  janitor::adorn_totals()
}

{
  print("Cities per country")
  data |> 
    summarise(
      Cities = n(),
      .by = Country
    ) |> 
    arrange(
      desc(Cities)
    )
  }

{
  print("Countries and cities per region")
  data |> 
    summarise(
      Countries = n_distinct(Country),
      Cities = n(),
      .by = Region
    ) |> 
    arrange(
      desc(Cities)
    ) |> 
    janitor::adorn_totals()
}

{
  print("Median hospitals per capita in 2025 by region")
  data |> 
    summarise(
      Hosp_pc_2025 = median(
        Hosp_pc_2025, na.rm = TRUE
      ),
      .by = Region
    ) |> 
    mutate(
      "Persons/Hosp" = 1 / Hosp_pc_2025,
      Quartile = as.character(ntile(Hosp_pc_2025, 4)),
      Level = fct_recode(Quartile,
                         "low coverage" = "1",
                         "medium low coverage" = "2",
                         "medium high coverage" = "3",
                         "high coverage" = "4")
    ) |> 
    arrange(
      desc(Hosp_pc_2025)
    )
}

region <- "Europe"                     # Assign at will
{
  print(paste0("Checking outliers in ", region))
  data |> 
    na.omit() |> 
    filter(
      Region == region &
        Hosp_pc_2025 >
        quantile(Hosp_pc_2025, 0.75) +
        1.5 * IQR(Hosp_pc_2025)
    ) |> 
    select(ID, Country, WB_Income_Gr, Hosp_pc_2025) |> 
    arrange(
      desc(Hosp_pc_2025)
    )
}

{
  print("Cities with same name in different countries")
  duplicates <- data |> 
    group_by(City) |> 
    filter(n() > 1) |> 
    ungroup()
  
  duplicates |> 
    select(ID, City, Country) |> 
    arrange(City, Country)
  }

check_outliers_in_country <- function(country) {
  data |> 
    na.omit() |> 
    filter(
      Country == country &
        Hosp_pc_2025 >
        quantile(Hosp_pc_2025, 0.75) +
        1.5 * IQR(Hosp_pc_2025)
    ) |> 
    select(ID, Country, WB_Income_Gr, Hosp_pc_2025) |> 
    arrange(
      desc(Hosp_pc_2025)
    )
}

# 4 Answering questions ---------------------------------------------------

## 4.1 How does my city compare in the regional and world context ---------

data |> filter(City == "Budapest")         # Read desired city ID

my_city_id <- 964                          # Manually input desired city ID

{my_city <-
  data |> 
  filter(ID == my_city_id) |>
  select(ID, Country, City, Region)

my_hosp_pc_2025 <- 
  data |> 
  filter(ID == my_city$ID) |> 
  pull(Hosp_pc_2025)

my_region_hosp_pc_2025 <- 
  data |> 
  filter(Region == my_city$Region) |> pull(
    median(Hosp_pc_2025, na.rm = TRUE)
  )

regional_graph <- 
data |> 
  filter(Region == my_city$Region) |> 
  select(ID, City, Country, WB_Income_Gr, Hosp_pc_2025, Pharm_pc_2025) |> 
  mutate(
    Country = forcats::fct_reorder(
      as_factor(Country), Hosp_pc_2025, .fun = median, .na_rm = TRUE
    )                              # Gives clarity to the graph
  ) |> 
  ggplot(
    aes(x = Hosp_pc_2025, y = Country)
  ) +
  geom_boxplot() +
  ggthemes::theme_tufte() +        # Maximal data, minimal ink
  geom_point(
     aes(x = my_hosp_pc_2025,
         y = my_city$Country),
     shape = 2,
     colour = "orange"
  ) +                              # Shows my desired city
  geom_vline(
    xintercept = median(
      my_region_hosp_pc_2025, na.rm = TRUE
    )                              # Line for the region median
  ) +
  labs(
    title = "Coverage hospitals per capita in 2025 in the region",
    caption = "Vertical line shows the regional median"
  ) +
  xlab("Coverage as hospitals per capita")

global_graph <- 
  data |> 
  select(ID, City, Region, Country, WB_Income_Gr, Hosp_pc_2025, Pharm_pc_2025) |> 
  mutate(
    Region = forcats::fct_reorder(
      as_factor(Region), Hosp_pc_2025, .fun = median, .na_rm = TRUE
    )                              # Gives clarity to the graph
  ) |> 
  ggplot(
    aes(x = Hosp_pc_2025, y = Region)
  ) +
  geom_boxplot() +
  ggthemes::theme_tufte() +        # Maximal data, minimal ink
  geom_point(
    aes(x = my_hosp_pc_2025,
        y = my_city$Region),
    shape = 2,
    color = "orange"
  ) +                              # Shows my desired city
  geom_vline(
    xintercept = median(
      data$Hosp_pc_2025, na.rm = TRUE
    )                              # Line for the region median
  ) +
  annotate("text",
           x = my_hosp_pc_2025 + 3e-4,
           y = "Oceania",          # Gives space for the comment
           label = paste0(
             "Coverage for ", my_city$City, " in
             2025 is: ", my_hosp_pc_2025, "
             or ", round(1 / my_hosp_pc_2025, 0), " people per hospital"
           )
           ) +
  annotate("segment",
           x = my_hosp_pc_2025 + 0.1e-4,
           xend = my_hosp_pc_2025 + 2.5e-4,
           y = my_city$Region,
           yend = "Oceania") +
  labs(
    title = "Coverage hospitals per capita in 2025 wordwide",
    caption = "Vertical line shows the global median"
  ) +
  xlab("Coverage as hospitals per capita")

regional_graph + global_graph
}

## 4.2 Which cities have the most hospitals per capita in 2025 -----------

{
  print("Top ten countries by hospitals per capita")
  data |> 
    na.omit() |>
    select(
      Country, Population, Hosp_pc_2025
    ) |> 
    summarise(
      hospitals_pc_2025 = weighted.mean(Hosp_pc_2025, Population),
      .by = Country) |> 
    arrange(
      desc(hospitals_pc_2025)
    ) |>
    head(10)
}

## 4.3 Which cities have the most hospitals -------------------------

{
  print("Top ten cities by hospitals")
  data |> 
    na.omit() |> 
    mutate(
      hospitals_2025 = round(
        Population * Hosp_pc_2025,
        0),
      .by = City,
      coverage = Population / hospitals_2025,
    ) |> 
    select(
      ID, Country, City, Population, hospitals_2025, coverage
    ) |> 
    arrange(
      desc(hospitals_2025)
    ) |> 
    head(10)
}

## 4.4 Is there an association between income group and hospitals per capita coverage? ----------------------------------------------------------------

data |> 
  na.omit() |> 
  mutate(
    Quartile = as.character(ntile(Hosp_pc_2025, 4)),
    coverage_level = fct_recode(Quartile,
                                "low" = "1",
                                "medium low" = "2",
                                "medium high" = "3",
                                "high" = "4")
  ) |> 
  select(WB_Income_Gr, coverage_level, Hosp_pc_2025) |> 
  ggplot(
    aes(forcats::fct_relevel(WB_Income_Gr, "High income", "Upper Middle", "Lower Middle", "Low income"),
        Hosp_pc_2025, fill = WB_Income_Gr)
  ) +
  theme_tufte() +
  geom_boxplot() +
  geom_jitter(alpha = 0.5, width = 0.15, size = 1) +
  theme(legend.position = "none") +
  labs(
    title = "Distribution of coverage per capita in 2025 per World Bank income groups",
    caption = "No the high income group of countries has the higher median coverage but the Upper Middle income group of countries, low income countries have the lower coveraga") +
    xlab("Income groups") +
  ylab("Hospitals per capita in 2025")
