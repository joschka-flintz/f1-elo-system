# f1-elo-system

This fun project constructs a very simple ELO system for Formula 1 drivers that
compares drivers with their team mates and opponents from other constructors, taking
into account differences in constructors' car quality, to determine who
is the greatest Formula 1 driver of all time. 

## Data

The data covers all World Championship Grand Prix from 1950 to 2026 (sprint races and the
Indianapolis 500 of 1950–1960 are excluded).

- **1950–2024:** provided by [Vopani](https://www.kaggle.com/rohanrao) and available on [Kaggle](https://www.kaggle.com/datasets/rohanrao/formula-1-world-championship-1950-2020). Big thanks to him for collecting and sharing the data.
- **2025–2026:** taken from the race reports on [Wikipedia](https://en.wikipedia.org/wiki/2026_Formula_One_World_Championship) and brought into the same format (same columns, driver, constructor and circuit IDs). Stored in `data/processed/race_data_2025_2026.rds`. The script used to collect it is not part of this repository.

`code/01_data_prep.R` turns the raw Kaggle CSV files into race-level data, appends the 2025–2026 seasons
and saves the result as `data/processed/race_data_final.rds`, which the app and the analysis scripts use.

## App

The Shiny app (`app.R`) runs the Elo system with adjustable parameters and shows the rankings, the
duels of a driver in a single race, and rating developments over time. An explanation of the system
is in `www/info.qmd` (shown in the app's "About" tab; render it to `www/info.html` after changes).
To run the app locally, open the project in RStudio and run `shiny::runApp()`.

For more information on the ELO system and to run the system yourself, visit this [shiny application](https://joschka-flintz.shinyapps.io/f1-elo-system/).