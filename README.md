# Descriptive Data Analysis Dashboard (R Shiny)

An interactive statistical dashboard built with **R and Shiny**. Users upload their own CSV or Excel workbook, select sheets and variables, and explore descriptive statistics, time-based patterns, distributions, and correlations.


## Dashboard Preview

<p align="center">
  <img
    src="./Screenshots/dashboard-overview.png"
    alt="R Shiny Dashboard Overview"
    width="100%"
  />
</p>

### Daily Trend Analysis

![Daily Trend](./Screenshots/daily-trend.png)

### Correlation Analysis

![Correlation Analysis](./Screenshots/correlation-analysis.png)


> **Data privacy note:** This repository does not include a dataset. The application is designed for manual file upload. Do not upload confidential, personal, or organization-owned datasets to this public repository.

## Application Overview

The application is implemented as a single Shiny file (`app.R`) containing both the user interface and server logic.

### Features

| Module | Functionality |
|---|---|
| Data Table | Preview uploaded data in an interactive table |
| Daily Trend | Compare daily averages across selected sheets and years |
| Overall Distribution | Explore a histogram with density curve and a boxplot |
| Average Trend | Examine monthly, annual, or seasonal averages |
| Data Distribution | Compare variable distributions by month, year, or season |
| Correlation Analysis | Run Pearson or Spearman correlation between selected numeric variables |
| Export | Download correlation results as an Excel workbook and save the displayed correlation result as a PNG image |

## Input Data

The app supports manual upload of:

- `.csv`
- `.xlsx`
- `.xls`

For Excel workbooks, users can select a worksheet. The app also asks the user to select a date column for time-based analysis.

For correlation analysis, select two numeric variables. The application reports the correlation estimate, direction, strength category, p-value, and a significance label.

## Technology Stack

- R
- Shiny
- bslib
- Plotly
- dplyr
- tidyr
- lubridate
- readxl
- readr
- DT
- ggplot2
- openxlsx
- shinyscreenshot

## Run Locally

### 1. Install R

Install a current version of R from [CRAN](https://cran.r-project.org/).

### 2. Install the required packages

Open R or RStudio in this project folder and run:

```r
source("install_packages.R")
```

### 3. Run the application

```r
shiny::runApp()
```

Alternatively, open `app.R` in RStudio and select **Run App**.

## Screenshots

Application screenshots will be added to the `Screenshots/` folder.

When adding screenshots to this public repository, use a synthetic or otherwise approved demonstration dataset. Check that filenames, locations, operational measurements, and other potentially confidential information are not visible.

## Important Analytical Note

The current application assigns the seasonal categories using the following rule in its processing logic:

- May–September: `Kemarau`
- Other months: `Hujan`

This is a fixed rule in the supplied source code. Review or adapt it when applying the dashboard to a different region, dataset, or seasonal definition.

## Limitations and Usage Notes

- A date column that can be parsed as a date is required for the current processing workflow.
- Time-based analysis depends on the selected date column.
- Correlation analysis requires at least two suitable numeric variables and enough valid observations.
- Results depend on the quality, format, and meaning of the dataset uploaded by the user.
- The repository contains the source code and setup instructions, not a hosted live Shiny service.

## Repository Structure

```text
R-Shiny-Descriptive-Analysis-Dashboard/
├── app.R
├── install_packages.R
├── .gitignore
├── README.md
└── Screenshots/
```

## Portfolio Context

This project demonstrates the development of an interactive data analysis application using R Shiny, including data import, data transformation, statistical exploration, interactive visualization, correlation analysis, and export functionality.
