# Case Study: India EV Charging Demand Visualization & Forecasting Dashboard

**Name:** Harshita Bogineni  
**Registration Number:** 23MID0043  
**Course Title:** Advanced Data Visualization Techniques  
**Course Code:** CSI3005  

---

## Introduction

The rapid growth of electric vehicles (EVs) in India has increased the need for accessible and well-distributed charging infrastructure. Monitoring how charging stations are distributed across states, how infrastructure has expanded over time, and where future growth may occur is important for planners, policymakers, and private stakeholders. This case study presents an R-based Shiny dashboard designed to visualize and forecast EV charging infrastructure trends across India.

## Objective of the Study

The primary objective of this project is to develop an interactive dashboard that:
1. Maps the state-wise distribution of EV charging stations across India.
2. Compares charging infrastructure counts across states, years, and station categories.
3. Highlights concentration patterns in EV charging deployment.
4. Forecasts near-term future growth in charging station totals.

## Problem Statement

Public EV charging information is often spread across separate reports and tables, making comparison difficult. Decision-makers need a unified visual tool that can summarize state-level charging infrastructure, yearly growth, and category-wise deployment in one place. Without such a dashboard, it is harder to identify leading states, lagging regions, and broad national growth patterns.

## Methodology

The project follows a structured workflow covering data loading, cleaning, transformation, and interactive visualization.

```mermaid
flowchart TD
    subgraph Data Sources
        A[State Charging CSVs]
        B[Yearly Charging CSV]
        C[GADM India State Boundaries]
    end

    subgraph Application Backend
        D[R Script: app.R]
        A -->|Read and Clean| D
        B -->|Read and Clean| D
        C -->|Load Map Data| D
        D -->|Derive Metrics| E[Comparative State-Year Data]
        E -->|Linear Regression| F[Forecast Output]
    end

    subgraph Frontend Interfaces
        G[Leaflet Map]
        H[ggplot2 Comparison Charts]
        I[Forecast Plot and Table]
        E --> G
        E --> H
        F --> I
    end
```

1. **Setup and Dependencies**: The environment is initialized using `install_packages.R`, which installs the libraries required by the dashboard.
2. **Data Processing Inside the App**: The app loads four CSV files, cleans numeric and text fields, and creates a comparative state-year dataset from the available totals.
3. **Forecasting Layer**: A linear regression model is applied to yearly charging station totals to estimate future values with confidence intervals.
4. **Interactive Presentation**: The Shiny dashboard presents the processed information through charts, summary cards, and a choropleth map.

## Data Collection

Data for the project comes from public tabular datasets and administrative map files:
- **State-wise Charging Totals**: CSV files containing counts of EV charging stations by Indian state.
- **Category-wise Counts**: A CSV file containing city and highway-linked charging station totals.
- **Yearly National Totals**: A CSV file containing year-wise public charging station counts.
- **Geographic Boundaries**: India state boundary data downloaded and cached using the `geodata` package.

## Analysis

The analytical core of the dashboard relies on R packages for cleaning, visualization, and basic modeling:
- **Data Cleaning**: `readr`, `dplyr`, and `stringr` are used to parse and standardize the raw tabular inputs.
- **Comparative Allocation**: State-wise 2025 shares are used to proportionally distribute yearly national totals and build a state-year comparison matrix.
- **Geospatial Visualization**: `sf` and `leaflet` are used to present state-wise charging infrastructure on an India map.
- **Forecasting**: A linear regression model estimates future station growth and displays confidence intervals.

## Results

*(Insert screenshots from the running dashboard in the final submission.)*

1. **Interactive Geographic View**: The Leaflet choropleth map displays the state-wise distribution of charging stations across India.
   > **[Insert Screenshot of the India Map here]**

2. **Comparative State Analysis**: Bar charts and heatmaps reveal clear differences in charging station concentration between states.
   > **[Insert Screenshot of the State Comparison Charts here]**

3. **Infrastructure Concentration**: Pareto and growth views highlight that a limited number of states account for a large share of visible infrastructure growth.
   > **[Insert Screenshot of the Pareto or Growth Chart here]**

4. **Predictive Modeling**: The forecast module displays historical values and predicted future station totals with confidence intervals.
   > **[Insert Screenshot of the Forecast Chart here]**

## Conclusion

This project demonstrates how public EV charging datasets can be transformed into an interactive and academically useful visualization dashboard. By combining state-wise mapping, comparative charts, and forecasting within a single Shiny application, the dashboard supports clearer interpretation of EV charging infrastructure trends across India.
