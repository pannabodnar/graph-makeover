#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: setup

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
#
#
#
#
#
#
#
#
#
#
#| label: find-files

#| label: find-files

# Specify the full names of the two CSV files
file_emp <- "Employment rate - monthly data (IT1,150_872_DF_DCCV_TAXOCCUMENS1_1,1.0).csv"

file_unemp <- "Unemployment rate - monthly data (IT1,151_874_DF_DCCV_TAXDISOCCUMENS1_1,1.0).csv"
#
#
#
#
#
#
#
#
#
#| label: dates

start_date <- as.Date("2018-01-01")
end_date <- as.Date("2025-12-01")

# Date when the Meloni government took office
gov_start <- as.Date("2022-10-22")
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: load-data

read_istat <- function(file, age, indicator_name) {

  data <- read_csv(file, show_col_types = FALSE)

  # Keep only the total population and the selected age group
  data <- data |>
    filter(SEX == 9, AGE == age)

  # Keep only the date, value and indicator name
  data <- data |>
    transmute(
      date = as.Date(paste0(TIME_PERIOD, "-01")),
      value = Observation,
      indicator = indicator_name
    )

  return(data)
}

# Load the employment rate (15-64)
emp <- read_istat(
  file_emp,
  "Y15-64",
  "Employment rate (15–64)"
)

# Load the unemployment rate (15-74)
unemp <- read_istat(
  file_unemp,
  "Y15-74",
  "Unemployment rate (15–74)"
)
#
#
#
#
#
#
#
#| label: combine-data

labour <- bind_rows(emp, unemp)

# Keep observations between 2018 and 2025
labour <- labour |>
  filter(date >= start_date, date <= end_date)

# Make indicator a factor to control the order in the graph
labour$indicator <- factor(
  labour$indicator,
  levels = c(
    "Employment rate (15–64)",
    "Unemployment rate (15–74)"
  )
)

# Check that there are no missing values
stopifnot(!anyNA(labour$value))
stopifnot(!anyNA(labour$date))
#
#
#
#
#
#
#
#
#
#| label: annual-check

annual_data <- labour |>

  # Extract the year from the date
  mutate(year = as.integer(format(date, "%Y"))) |>

  # Calculate the average for each indicator and year
  group_by(indicator, year) |>
  summarise(
    mean = round(mean(value), 1),
    .groups = "drop"
  )

# Put the years into separate columns
annual_data <- annual_data |>
  pivot_wider(
    names_from = year,
    values_from = mean
  )

# Display the results
knitr::kable(annual_data)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: graph-preparation

# Define the y-axis range for each indicator
y_limits <- tibble(
  indicator = factor(
    c(
      "Employment rate (15–64)",
      "Employment rate (15–64)",
      "Unemployment rate (15–74)",
      "Unemployment rate (15–74)"
    ),
    levels = levels(labour$indicator)
  ),

  value = c(54, 64, 4, 14),

  date = start_date
)

# Choose colour-blind-friendly colours
pal <- c(
  "Employment rate (15–64)" = "#0072B2",
  "Unemployment rate (15–74)" = "#D55E00"
)

# Find the last observation for each indicator
last_points <- labour |>
  group_by(indicator) |>
  slice_max(date, n = 1)

# Prepare the label for the Meloni government
gov_label <- tibble(
  indicator = factor(
    "Employment rate (15–64)",
    levels = levels(labour$indicator)
  ),
  date = gov_start,
  value = 63.6,
  label = "Meloni government\n(Oct 2022)"
)
#
#
#
#
#
#
#
#| label: fig-base
#| fig-cap: "Source: ISTAT, Labour force survey – monthly data (IstatData, edition 29 Oct 2026)."
#| fig-alt: "Two line charts of Italian labour-market rates, January 2018 to December 2025. Top: the employment rate (age 15-64) was about 58-59% in 2018-2019, fell to about 57% during the 2020 Covid shock, and has risen steadily since 2021 to 62.6% in December 2025. Bottom: the unemployment rate fell from about 11% in 2018 to 5.7% in December 2025, with a temporary drop and rebound in 2020. A dashed line marks October 2022, when the Meloni government took office; both trends were already under way before that date."
#| fig-width: 9
#| fig-height: 7

ggplot(labour, aes(x = date, y = value, colour = indicator)) +

  # Set the y-axis limits
  geom_blank(data = y_limits) +

  # Add a vertical line for the start of the Meloni government
  geom_vline(
    xintercept = gov_start,
    linetype = "dashed",
    colour = "grey45"
  ) +

  # Add a label next to the vertical line
  geom_text(
    data = gov_label,
    aes(label = label),
    colour = "grey30",
    hjust = 1.05,
    vjust = 1,
    size = 3.2,
    lineheight = 0.9
  ) +

  # Draw the two lines
  geom_line(linewidth = 0.9) +

  # Highlight the last observation
  geom_point(
    data = last_points,
    size = 2.2
  ) +

  # Add the value of the last observation
  geom_text(
    data = last_points,
    aes(label = sprintf("%.1f%%", value)),
    hjust = -0.25,
    size = 3.6,
    fontface = "bold",
    show.legend = FALSE
  ) +

  # Put the indicators into separate panels
  facet_wrap(
    ~ indicator,
    ncol = 1,
    scales = "free_y"
  ) +

  # Apply our chosen colours
  scale_colour_manual(
    values = pal,
    guide = "none"
  ) +

  # Format the x-axis
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y",
    expand = expansion(mult = c(0.01, 0.08))
  ) +

  # Format the y-axis as percentages
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    breaks = scales::breaks_width(2)
  ) +

  # Add the title and subtitle
  labs(
    title = "Italy: employment up, unemployment down – trends that began before October 2022",
    subtitle = "Monthly, seasonally adjusted. Both panels span 10 percentage points.",
    x = NULL,
    y = NULL
  ) +

  # Apply a clean visual style
  theme_minimal(base_size = 12) +

  theme(
    strip.text = element_text(
      face = "bold",
      hjust = 0,
      size = 12
    ),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    plot.title.position = "plot"
  )
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
