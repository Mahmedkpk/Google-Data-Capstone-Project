# Cyclistic: how members and casual riders use bike share differently

Capstone case study for the Google Data Analytics Professional Certificate (October 2024), done end to end in R.

**Read the report:** [Cyclistic.html](https://mahmedkpk.github.io/Google-Data-Capstone-Project/Cyclistic.html) · [PDF](Google%20Data%20Analytics%20Capstone%20Project.pdf)

## Question

Cyclistic, a Chicago bike-share company, wants to turn casual riders into annual members. How do the two groups ride differently?

## Data

12 months of public Divvy trip data (June 2023 to May 2024): **5.74 million rides**, 13 fields per ride.

## Method

1. Combined the 12 monthly files into one table and harmonised their timestamp formats.
2. Cleaned: removed empty rows and columns, computed ride duration, dropped rides under 1 minute or over 1 day.
3. Compared members and casual riders by day of week, month, ride length, hour of day, top start and end stations, and bike type.

I started with SQL in BigQuery and Tableau, then moved the whole analysis to R (tidyverse, lubridate, ggplot2) when the free tiers' limits got in the way.

## Key findings

<!-- Ahmed: add 3 one-line findings with numbers from the report, e.g. "Casual riders' rides are X min longer on average" -->

## Files

| File | What it is |
| --- | --- |
| `Cyclisitic.Rmd` | The R Markdown analysis |
| `Cyclistic.html` | The rendered report |
| `Final Cyclist Revised.R` | The analysis as a plain R script |
| `Google Data Analytics Capstone Project.pdf` | PDF version |
