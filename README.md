# Where Does Great Coffee Come From?

An interactive R Shiny dashboard on **1,309 Arabica coffee samples** scored by Coffee Quality Institute tasters between 2010 and 2018. It answers three plain questions for everyday coffee drinkers: which countries grow the best coffee, whether farm height matters, and what each country's coffee tastes like.

**[Open the live dashboard →](https://neelraj.shinyapps.io/coffee-quality-dashboard/)** (free hosting: the app may take 10–20 seconds to wake up)

![Origin & altitude tab: KPI cards, score scale, country ranking and farm-height comparison](docs/screenshots/page1_origin.png)

## Key findings

| | |
|---|---|
| **Origin** | Ethiopia scores highest (85.5 out of 100), then Kenya (84.3). Nicaragua is last of the 19 countries with at least 10 samples (80.5). |
| **Altitude** | Coffee from high farms (1,500 m and above) scores 1.0 point above average; low and medium farms score 0.5 below. That is a 1.4-point gap, widening to 1.9 points for washed coffee only. |
| **Taste** | Ethiopian coffee beats the average on all six qualities (aroma, flavor, aftertaste, acidity, body, balance); Mexican coffee is below it on all six. |
| **Preparation** | Coffee dried in the fruit edges out washed coffee on all six qualities, but by at most 0.11 points out of 10. |
| **Overall** | The average sample scores 82.2; 8% (106 samples) reach "excellent" (85+). |

These are associations, not causes: farms choose which samples to submit, and some countries have few samples.

## The dashboard

Three tabs, four filters (countries, bean preparation, farm height, year tasted), four KPI cards and four interactive charts. Every chart title is a sentence computed from the current filters, and hovering shows exact values and sample counts.

| Tab | What it shows |
|---|---|
| **Origin & altitude** | Ranked dot plot of countries (optional spread and all countries), diverging bars by farm height (optional scatter of every sample with a trend line) |
| **Taste profile** | Heatmap of six taste qualities for your chosen countries vs. the average sample; washed vs. dried-in-fruit comparison; glossary |
| **About the data** | Source, cleaning steps, definitions, limitations, and the highest-scoring samples in the current selection |

The look borrows from a coffee roastery: espresso header and sidebar, cream page, caramel accent. Caramel ("better") and slate blue ("worse") stay distinct for colour-blind readers, and every coloured value also carries a printed label.

![Taste profile tab](docs/screenshots/page2_taste.png)

## Run it locally

Requires R 4.3 or later.

```r
install.packages(c("shiny", "bslib", "bsicons", "dplyr", "tidyr", "ggplot2", "ggiraph", "scales"))
shiny::runApp("app")
```

The cleaned data (`app/data/coffee_clean.csv`, 100 KB) is included, so the app runs straight after cloning.

## Rebuild the data

1. Download `merged_data_cleaned.csv` from the [Coffee Quality Database from CQI on Kaggle](https://www.kaggle.com/datasets/volpatto/coffee-quality-database-from-cqi) into `data/raw/`.
2. From the repo root, run `Rscript pipeline/prep_coffee.R` (needs `dplyr`, `readr`, `stringr`). It rewrites `app/data/coffee_clean.csv`.

The raw file is not stored here: it includes owner, producer and contact names that the dashboard does not need.

**Cleaning:** kept Arabica only (the 28 Robusta samples use a different scoring protocol), dropped one sample scored 0 and one with no country, set altitudes outside 200–3,000 m to missing (272 samples have no farm height), and grouped processing methods into washed, dried in the fruit (natural) and other.

## Write-up

[Report (PDF)](docs/report.pdf): audience, questions, design choices and the reasoning behind each chart. LaTeX source in [report/](report/).

## Repository layout

```
app/        Shiny dashboard (app.R) and the cleaned data
pipeline/   prep_coffee.R: raw Kaggle file -> app/data/coffee_clean.csv
docs/       report PDF and dashboard screenshots
report/     LaTeX source of the report
```

## Data and credits

Data: *Coffee Quality Database from CQI* by D. Volpatto, [Kaggle](https://www.kaggle.com/datasets/volpatto/coffee-quality-database-from-cqi), originally collected from the Coffee Quality Institute's review pages. This is an independent analysis, not affiliated with or endorsed by the Coffee Quality Institute.

## License

Code is released under the [MIT License](LICENSE).
