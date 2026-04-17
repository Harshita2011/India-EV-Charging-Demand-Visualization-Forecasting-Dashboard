# India EV Charging Demand Visualization & Forecasting Dashboard

## Overview
This application analyzes EV charging infrastructure trends across India using public CSV datasets and an R Shiny dashboard.

The current version does not use ACN, Open Charge Map, or a separate `data_prep.R` pipeline. All required data is read directly by `app.R`.

## Setup Instructions

### 1. Provide the Required CSV Files
Place these files in any one of the following locations:
- `d:/EV/`
- `d:/EV/data/`
- `d:/Downloads/`

Required files:
- `RS_Session_267_AU_581_C_i.csv`
- `RS_Session_267_AU_3266_2_0.csv`
- `RS_Session_258_AU_1241_3.csv`
- `RS_Session_267_AU_3929_E.ii_.csv`

If any of these files are missing, the dashboard will stop with a dataset not found error.

### 2. Install Dependencies
Run this in R:

```r
source("install_packages.R")
```

### 3. Run the Dashboard
Run the app from R or RStudio:

```r
shiny::runApp("d:/EV")
```

The app will automatically cache India state boundaries inside `data/gadm/` using the `geodata` package when needed.

## Features
- State-wise EV charging station comparison
- Year-wise trend and growth analysis
- Category-wise comparison for city and highway-linked charging stations
- India choropleth map using state boundaries
- Linear regression forecast with confidence intervals
