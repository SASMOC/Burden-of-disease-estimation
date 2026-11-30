## leading causes of deaths in KENYA
# Load required libraries
required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor", 
  "scales", "knitr", "kableExtra", "ggplot2", "patchwork",
  "stringr", "here"
)

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}
deaths_df<-data.table::fread(
  "../Burden-of-disease-estimation/Causes of death in kenya.csv"
)
library(dplyr)
library(ggplot2)
## The top 30 causes of death in Kenya
top30_causes <- deaths_df |>
  group_by(year, cause_of_death) |>
  summarise(
    total_deaths = sum(deaths, na.rm = TRUE),
    .groups = "drop"
  ) |>
  group_by(year) |>
  slice_max(
    order_by = total_deaths,
    n = 30,
    with_ties = FALSE
  ) |>
  ungroup()

## Plot the deaths
ggplot(
  top30_causes,
  aes(
    x = reorder(cause_of_death, total_deaths),
    y = total_deaths
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  facet_wrap(~year, scales = "free_y") +
  labs(
    title = "Top 30 Leading Causes of Death by Year: KNBS reported deaths",
    x = "Cause of Death",
    y = "Total Deaths"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.y = element_text(size = 7)
  )


library(tidytext)

top30_causes |>
  filter(!grepl("Other causes",cause_of_death,ignore.case = TRUE))|>
  ggplot(
    aes(
      x = reorder_within(cause_of_death, total_deaths, year),
      y = total_deaths
    )
  ) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_x_reordered() +
  facet_wrap(~year, scales = "free_y", ncol=2) +
  labs(
    title = "Top 30 Leading Causes of Death by Year: KNBS reported deaths",
    x = "Cause of Death",
    y = "Total Deaths"
  ) +
  theme_minimal() +
  theme(
    title = element_text(size = 14, face = "bold"),
    legend.position = "bottom",
    axis.text.y = element_text(size = 10),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12)
  )

ggsave(
  "top30_CRVS.png",
  width = 15,
  height = 18,
  dpi = 300
)


## Summary from the TRACKER DATA on the leading causes of death

tracker_data<-copy(df_dfs)
top_30_tracker<-tracker_data|>
  filter(`M&MCCoD  Reporting Mode`=="Mortality", between(Year,2022,2026))|>
  group_by(
    Year,
    Level4
  )|>
  summarise(total_deaths_tracker=sum(number))|>
  arrange(
    desc(total_deaths_tracker),desc(Year)
  )|>
  ungroup()
  
top_30_tracker1<-top_30_tracker|>
group_by(Year) |>
  slice_max(
    order_by = total_deaths_tracker,
    n = 30,
    with_ties = FALSE
  ) |>
  ungroup()|>
  mutate(
    Level4 = str_wrap(Level4, width = 40),
    Level4_short = str_trunc(Level4, width = 25, side = "right")
  )|>
  na.omit()

## Plot for it
  ggplot(
    top_30_tracker1,
    aes(
      x = reorder_within(Level4, total_deaths_tracker, Year),
      y = total_deaths_tracker
    )
  ) +
  geom_col(fill = "firebrick") +
  coord_flip() +
  scale_x_reordered() +
  facet_wrap(~Year, scales = "free_y", space="free_x", ncol=2) +
  labs(
    title = "Top 30 Leading Causes of Death by Year (Tracker Data)",
    subtitle = "Mortality reports, 2022–2026",
    x = "Cause of Death",
    y = "Total Deaths"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.y = element_text(size = 7),
    plot.title = element_text(face = "bold")
  )
  
  ## Save the plot as tracker-top 30 causes of death
  
  ggplot(
    top_30_tracker1,
    aes(
      x = reorder_within(Level4_short, total_deaths_tracker, Year),
      y = total_deaths_tracker
    )
  ) +
    geom_col(fill = "firebrick") +
    coord_flip() +
    scale_x_reordered() +
    facet_wrap(~Year, scales = "free_y", ncol = 2) +
    labs(
      title = "Top 30 Leading Causes of Death by Year (Tracker Data)",
      subtitle = "Mortality reports, 2022–2026",
      x = "Cause of Death",
      y = "Total Deaths"
    ) +
    theme_minimal() +
    theme(
      title = element_text(size = 14, face = "bold"),
      legend.position = "bottom",
      axis.text.y = element_text(size = 10),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12)
    )
  ggsave(
    "top30_tracker.png",
    width = 12,
    height = 20,
    dpi = 300
  )
