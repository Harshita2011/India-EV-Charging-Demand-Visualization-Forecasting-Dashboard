# India EV Charging Demand Visualization & Forecasting Dashboard

## 1. Project Overview
This project is an R Shiny dashboard for analyzing EV charging infrastructure trends across India. It combines public tabular datasets, comparative visualizations, a state-wise map, and a simple forecasting module to support academic and policy-oriented analysis.

### Key Features
- **State-wise Analysis**: Compare charging station counts across Indian states.
- **Year-wise Trends**: Track national EV charging infrastructure growth over time.
- **Category Comparison**: Analyze charging station counts across city and highway-linked categories.
- **Geospatial Visualization**: Display state-wise station intensity on an India choropleth map.
- **Forecasting**: Project future charging station totals using linear regression.

---

## 2. Technology Stack
- **Language**: R
- **Web Framework**: Shiny with `bslib`
- **Data Processing**: `dplyr`, `readr`, `stringr`, `tidyr`, `scales`
- **Visualization**: `ggplot2`, `leaflet`
- **Geospatial Processing**: `sf`, `geodata`
- **Modeling**: base R linear regression

---

## 3. Project Architecture and File Structure

The project follows a simple flow: Setup -> Data Loading -> Visualization -> Forecasting.

```text
d:/EV/
|-- install_packages.R
|-- app.R
|-- README.md
|-- project.md
|-- Case_Study.md
`-- data/
    `-- gadm/
```

### Component Breakdown

#### A. Setup (`install_packages.R`)
Installs the packages required by the dashboard.

#### B. Dashboard (`app.R`)
The application reads four public CSV files directly, cleans labels and numeric values, derives comparative yearly estimates for states, loads India state boundaries, and renders the dashboard views.

#### C. Data Inputs
The app expects these CSV files to exist in `d:/EV/`, `d:/EV/data/`, or `d:/Downloads/`:
- `RS_Session_267_AU_581_C_i.csv`
- `RS_Session_267_AU_3266_2_0.csv`
- `RS_Session_258_AU_1241_3.csv`
- `RS_Session_267_AU_3929_E.ii_.csv`

---

## 4. Execution Workflow

1. Install dependencies:
   ```r
   source("install_packages.R")
   ```
2. Make sure the four required CSV files are available in one of the supported lookup locations.
3. Launch the app:
   ```r
   shiny::runApp("d:/EV")
   ```

---

## 5. Analytical Approach

- **Data Cleaning**: Converts reported numeric fields into comparable numeric values and standardizes state labels.
- **State-Year Matrix**: Uses each state's 2025 share to proportionally allocate yearly national totals and create a comparison matrix.
- **Trend Analysis**: Computes year-over-year growth in charging station counts.
- **Forecasting**: Fits a linear regression model on yearly totals and produces forecast values with confidence intervals.
- **Mapping**: Uses GADM India state boundaries to render a state-wise choropleth map.

---

## 6. Potential Improvements
- Bundle the CSV inputs directly with the project for easier portability.
- Add district-level datasets for finer regional analysis.
- Upgrade the forecasting approach when longer and richer historical series are available.
