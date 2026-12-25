# Are National Parks Getting Overcrowded?

An interactive R Shiny app that explores whether America's National Parks are becoming overcrowded. It uses monthly visitation data for all 63 U.S. National Parks from 1979 to 2025 to look at how many people visit, where they go, and when they arrive.

**[Open the live app](https://isabellehennessy-national-parks-visitation.share.connect.posit.cloud/)**

## What's in the app

| Tab | What it shows |
| --- | --- |
| **Map** | Where visitors go. Circle size shows visits for the chosen year, visit type, and region. |
| **Trends** | How visits changed over time for up to 5 parks, including the 2020 COVID-19 dip. |
| **Seasonality** | Which months bring the crowds at the most-visited parks. |
| **Fastest Growing** | Which parks grew the most between any two years. |

## Key findings

- Visits grew for decades, dropped sharply in 2020, then bounced back to a record 94.3 million in 2024.
- Northern parks like Glacier and Yellowstone get most of their visitors in July and August. Those two months made up about 48% of Glacier's 2024 visitors.
- Desert parks like Joshua Tree show the opposite pattern and are busiest in winter and spring.

## Files

- `app.R`: the Shiny app
- `dataprep.R`: cleans the raw data and creates the two CSV files
- `park_monthly.csv`: cleaned monthly visits
- `park_yearly.csv`: cleaned yearly visits

The raw data files are too large for GitHub. You can download them from the links under Data sources. They're only needed to run `dataprep.R`, not the app.

## Run it on your computer

1. Download this repository (**Code > Download ZIP**) and unzip it.
2. Open `app.R` in RStudio and install any packages loaded at the top.
3. Click **Run App**.

## Data sources

- National Park Service. [NPS Visitor Use Statistics Data Package, 2025](https://catalog.data.gov/dataset/nps-visitor-use-statistics-data-package-2025). Data.gov.
- National Park Service. [Administrative Boundaries Centroids of National Park System Units](https://catalog.data.gov/dataset/administrative-boundaries-centroids-of-national-park-system-units). Data.gov.

## Data notes

- Negative correction values in the raw data were set to 0.
- New River Gorge became a National Park in 2020 and was added by its park code, since the location file still lists it as a National Preserve.
- Chiricahua became the 64th National Park in October 2026, after this data was published, so it is not included.
- Regions are the National Park Service regions listed in the location file.

## Author

Isabelle Hennessy
