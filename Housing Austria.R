library("tidyverse")
library("readODS")
library("janitor")
library("lubridate")
library("scales")
library("plotly")
library("patchwork")
library("ggplot2")
library("dplyr")

setwd("C:/Users/tosun/OneDrive/Projects/Housing Austria")

# ============================================================================
# Plot Theme
# ============================================================================


theme_housing <- function() {
  
  theme_minimal(base_size = 14) +
    
    theme(
      plot.title = element_text(
        face = "bold",
        size = 18
      ),
      
      plot.subtitle = element_text(
        size = 12,
        color = "gray40"
      ),
      
      axis.title = element_text(
        face = "bold"
      ),
      
      panel.grid.minor = element_blank(),
      
      legend.position = "bottom"
    )
}


# ============================================================================
# Cleanup
# ============================================================================

housing_t1 <- read_ods(
  "data/raw/mikrozensus_housing.ods",
  sheet = "Tabelle_1",
  skip = 4,
  col_names = FALSE
)


colnames(housing_t1) <- c(
  "quarter",
  "num_apartments_1000",
  "total_rent",
  "rent_per_m2",
  "net_rent",
  "net_rent_per_m2",
  "operating_costs",
  "operating_costs_per_m2"
)

housing_t1 <- housing_t1 %>%
  mutate(
    across(
      -quarter,
      as.numeric
    )
  )

# -----------------------------------------------------------------------------

housing_2 <- read_ods(
  "data/raw/mikrozensus_housing.ods",
  sheet = "Tabelle_2",
  skip = 2,
  col_names = FALSE
)

colnames(housing_2) <- c(
  "year",
  "austria",
  "burgenland",
  "carinthia",
  "lower_austria",
  "upper_austria",
  "salzburg",
  "styria",
  "tyrol",
  "vorarlberg",
  "vienna"
)

rent_levels <- housing_2[24:44, ]

rent_levels <- rent_levels %>%
  mutate(
    across(
      -year,
      as.numeric
    ),
    year = ifelse(year == 20212,
                  2021,
                  year),
    year = as.numeric(year)
  )


rent_long <- rent_levels %>%
  pivot_longer(
    cols = -year,
    names_to = "province",
    values_to = "rent"
  )


rent_m2 <- housing_2[46:66, ]

rent_m2 <- rent_m2 %>%
  mutate(
    across(
      -year,
      as.numeric
    ),
    year = ifelse(year == 20212,
                  2021,
                  year),
    year = as.numeric(year)
  )

rent_m2_long <- rent_m2 %>%
  pivot_longer(
    cols = -year,
    names_to = "province",
    values_to = "rent_m2"
  )

# -----------------------------------------------------------------------------

cpi <- read_ods(
  "data/raw/VPI.ods",
  skip = 1,
  col_names = TRUE
)

cpi <-cpi %>% 
  mutate(`Jahr / Monat` = str_replace(`Jahr / Monat`, "(\\D+)(\\d{2})1$", "\\1\\2")) %>% 
  slice(c(140:151, 153:164, 166:177, 179:190, 192:203, 205:208)) %>% 
  select("Jahr / Monat", "VPI 2020")

colnames(cpi) <- c(
  "year",
  "cpi"
)

cpi <- cpi %>%
  mutate(
    `year` = paste0(
      "20", str_extract(`year`, "\\d{2}")
    )
  )

cpi <- cpi %>%
  mutate(
    year = as.numeric(year),
    cpi = as.numeric(cpi)
  )

cpi_yearly <- cpi %>%
  group_by(year) %>%
  summarise(
    cpi = mean(cpi, na.rm = TRUE)
  )

# =============================================================================

# Vienna vs Other Provinces ---------------------------------------------------

rent_long <- rent_long %>%
  mutate(
    highlight = ifelse(
      province == "vienna",
      "Vienna",
      "Other Provinces"
    )
  )


ggplot(rent_long,
       aes(x = year,
           y = rent,
           group = province,
           color = highlight)) +
  
  geom_line(
    linewidth = 1.1,
    alpha = 0.8
  ) +
  
  scale_color_manual(
    values = c(
      "Vienna" = "red",
      "Other Provinces" = "gray75"
    )
  ) +
  
  labs(
    title = "Housing Costs Across Austrian Provinces",
    subtitle = "Vienna highlighted",
    x = "Year",
    y = "Average Monthly Rent (€)",
    color = ""
  ) +
  
  theme_minimal(base_size = 14)

# Housing Cost Acceleration ---------------------------------------------------

rent_growth <- rent_long %>%
  group_by(province) %>%
  arrange(year) %>%
  mutate(
    rent_growth = (
      (rent - lag(rent)) /
        lag(rent)
    ) * 100
  )

# Vienna only

rent_growth %>%
  filter(province == "vienna") %>%
  
  ggplot(aes(x = year,
             y = rent_growth)) +
  
  geom_line(linewidth = 1.3,
            color = "red") +
  
  geom_point(size = 2,
             color = "red") +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  labs(
    title = "Annual Housing Cost Growth in Vienna",
    subtitle = "Average rent including operating costs",
    x = "Year",
    y = "Growth Rate (%)"
  ) +
  
  theme_minimal(base_size = 14)

# Vienna vs Other Povinces

rent_growth <- rent_growth %>%
  mutate(
    highlight = ifelse(
      province == "vienna",
      "Vienna",
      "Other"
    )
  )

ggplot(rent_growth,
       aes(x = year,
           y = rent_growth,
           group = province,
           color = highlight)) +
  
  geom_line(alpha = 0.8,
            linewidth = 1.1) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  scale_color_manual(
    values = c(
      "Vienna" = "red",
      "Other" = "gray75"
    )
  ) +
  labs(
    title = "Housing Cost Growth Across Austrian Provinces",
    subtitle = "Vienna highlighted",
    x = "Year",
    y = "Annual Growth Rate (%)",
    color = ""
  ) +
  theme_minimal(base_size = 14)

rent_growth %>%
  filter(province == "vienna") %>%
  arrange(desc(rent_growth))


# Housing Prices €/m² ---------------------------------------------------------

rent_m2_growth <- rent_m2_long %>%
  group_by(province) %>%
  arrange(year) %>%
  mutate(
    growth_m2 = (
      (rent_m2 - lag(rent_m2)) /
        lag(rent_m2)
    ) * 100
  )


rent_m2_growth %>%
  filter(province == "vienna") %>%
  
  ggplot(aes(x = year,
             y = growth_m2)) +
  
  geom_line(
    linewidth = 1.3,
    color = "darkred"
  ) +
  
  geom_point(
    size = 2,
    color = "darkred"
  ) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  labs(
    title = "Rent per m² Growth in Vienna",
    subtitle = "Annual growth rates",
    x = "Year",
    y = "Growth Rate (%)"
  ) +
  
  theme_minimal(base_size = 14)


rent_m2_growth %>%
  group_by(province) %>%
  summarise(
    avg_growth = mean(
      growth_m2,
      na.rm = TRUE
    )
  ) %>%
  arrange(desc(avg_growth))


avg_growth <- rent_m2_growth %>%
  group_by(province) %>%
  summarise(
    avg_growth = mean(
      growth_m2,
      na.rm = TRUE
    )
  ) %>%
  arrange(avg_growth)

ggplot(avg_growth,
       aes(x = reorder(province,
                       avg_growth),
           y = avg_growth)) +
  
  geom_col() +
  
  coord_flip() +
  
  labs(
    title = "Average Annual Rent Growth per m²",
    subtitle = "2005–2025 average growth rates",
    x = "",
    y = "Average Growth Rate (%)"
  ) +
  
  theme_minimal(base_size = 14)

# =============================================================================
# Real rent

rent_long_recent <- rent_long %>%
  filter(year >= 2020)

rent_real <- rent_long_recent %>%
  left_join(cpi_yearly,
            by = "year")

rent_real <- rent_real %>%
  mutate(
    real_rent = (rent / cpi) * 100
  )


vienna_compare <- rent_real %>%
  filter(province == "vienna") %>%
  select(
    year,
    rent,
    real_rent
  ) %>%
  pivot_longer(
    cols = c(rent, real_rent),
    names_to = "type",
    values_to = "value"
  )

vienna_compare <- vienna_compare %>%
  mutate(
    type = recode(
      type,
      "rent" = "Nominal Rent",
      "real_rent" = "Real Rent"
    )
  )


ggplot(vienna_compare,
       aes(x = year,
           y = value,
           color = type)) +
  
  geom_line(linewidth = 1.4) +
  
  geom_point(size = 2.5) +
  
  labs(
    title = "Nominal vs Real Housing Costs in Vienna",
    subtitle = "Real rents adjusted using Austrian CPI (2020 = 100)",
    x = "Year",
    y = "Average Monthly Rent (€)",
    color = ""
  ) +
  
  theme_minimal(base_size = 14)


rent_real %>%
  filter(province == "vienna") %>%
  summarise(
    nominal_growth =
      ((last(rent) - first(rent)) /
         first(rent)) * 100,
    
    real_growth =
      ((last(real_rent) - first(real_rent)) /
         first(real_rent)) * 100
  )

real_growth <- rent_real %>%
  group_by(province) %>%
  summarise(
    total_real_growth =
      (
        (
          last(na.omit(real_rent)) -
            first(na.omit(real_rent))
        ) /
          first(na.omit(real_rent))
      ) * 100
  ) %>%
  arrange(desc(total_real_growth))

ggplot(real_growth,
       aes(x = reorder(province,
                       total_real_growth),
           y = total_real_growth)) +
  
  geom_col() +
  
  coord_flip() +
  
  labs(
    title = "Real Housing Cost Growth by Province",
    subtitle = "Inflation-adjusted growth since 2020",
    x = "",
    y = "Real Growth (%)"
  ) +
  
  theme_minimal(base_size = 14)

# =============================================================================
# Housing Burden

rent_2024 <- rent_long %>%
  filter(year == 2024)


income <- read_ods("data/raw/income.ods")
colnames(income) <- c(
  "province",
  "median"
)

income <- income %>%
  mutate(
    monthly_income = median / 14
  )

income <- income %>%
  mutate(
    province = recode(
      province,
      "Wien" = "vienna",
      "Tirol" = "tyrol",
      "Salzburg" = "salzburg",
      "Vorarlberg" = "vorarlberg",
      "Steiermark" = "styria",
      "Kärnten" = "carinthia",
      "Burgenland" = "burgenland",
      "Niederösterreich" = "lower_austria",
      "Oberösterreich" = "upper_austria",
      "Österreich" = "austria"
    )
  )

affordability <- rent_2024 %>%
  left_join(income, by = "province")


affordability <- affordability %>%
  mutate(
    housing_burden =
      (rent / monthly_income) * 100)


ggplot(affordability,
       aes(x = reorder(province,
                       housing_burden),
           y = housing_burden)) +
  
  geom_col(width = 0.7) +
  
  geom_text(
    aes(label = round(housing_burden, 1)),
    hjust = -0.2,
    size = 4
  ) +
  
  coord_flip() +
  
  geom_hline(
    yintercept = 30,
    linetype = "dashed",
    color = "red"
  ) +
  
  labs(
    title = "Housing Affordability Across Austrian Provinces",
    subtitle = "Share of median income spent on rent (2024)",
    x = "",
    y = "Housing Burden (%)",
    caption = "Source: Statistik Austria"
  ) +
  
  expand_limits(y = max(affordability$housing_burden) + 5) +
  
  theme_housing()


# =============================================================================
# Extract data sets for PBI dashboard


write_csv(rent_long,
          "data/clean/rent_long.csv")

write_csv(rent_real,
          "data/clean/rent_real.csv")

write_csv(affordability,
          "data/clean/affordability.csv")

write_csv(housing_t1,
          "data/clean/housing_t1.csv")

write_csv(rent_levels,
          "data/clean/rent_levels.csv")


write_csv(rent_levels,
          "data/clean/housing_2.csv")

write_csv(rent_m2,
          "data/clean/rent_m2.csv")

write_csv(rent_growth,
          "data/clean/rent_growth.csv")

write_csv(
  vienna_compare,
  "data/clean/vienna_compare.csv"
)