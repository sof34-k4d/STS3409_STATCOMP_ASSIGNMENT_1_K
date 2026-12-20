# Handover to Persons 2 and 3

The original files are in raw/. All three variables have 23,740 valid daily values, with zero missing values. The cleaned CSV is output/hanoi_climate_daily.csv. Columns: date, temperature (C), precipitation (mm/day), wind_speed (m/s), year, month, season. Use the full dataset for the data explorer.

Person 2: rainfall includes 32.26% exact zeros. For Gamma or Weibull models on wet days use precipitation > 0 and report conditional interpretation. Wind is strictly positive. Consider Normal models separately by season for temperature. All variables retain serial dependence after removing calendar-month means; do not interpret i.i.d. Fisher intervals as fully accounting for time dependence. Model selection should be supported by fit diagnostics.

Person 3: use output/hanoi_climate_daily.csv to implement time series, histogram and monthly means; see person1.R for the executed reproducible analysis. For monthly precipitation, the plotted statistic is mean daily rainfall (mm/day), not monthly total.

Run source("person1.R") in the project folder to recreate outputs. The report section in person1_report.Rmd contains verified results and can be incorporated into the group's manuscript. Rendering PDF requires RMarkdown and LaTeX; they are not installed on this computer. Figures are in output/figures.

The study covers a single GLDAS grid point near Hanoi, not a whole-country average or direct station observations.
