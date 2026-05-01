# CloneTracker Viewer

Standalone Shiny viewer for CloneTracker `paydata.rds` files.

The app copies the CloneTracker Shiny dashboard UI, server logic, plot builders, styling, and interactions into a self-contained project. It removes run discovery and pipeline execution, and replaces the data-loading layer with a small upload panel that reads an uploaded `.rds` file.

## Required Packages

Install the same R packages used by CloneTracker:

```r
install.packages(c(
  "shiny",
  "shinydashboard",
  "patchwork",
  "ggplot2",
  "DT",
  "ggiraph",
  "dplyr",
  "tidyr",
  "purrr",
  "tibble",
  "htmlwidgets",
  "htmltools",
  "glue",
  "jsonlite",
  "stringr",
  "forcats",
  "fontawesome"
))
```

## Run

From the parent directory:

```bash
Rscript -e "shiny::runApp('CloneTrackerViewer')"
```

## Usage

1. Open the app.
2. Upload a CloneTracker `paydata.rds`.
3. Select a patient/sample if the payload contains more than one.
4. Use the dashboard exactly as in CloneTracker.

The additional `Payload Structure` tab shows top-level payload names, `str(payload)`, and available patients/samples for debugging.

## Payload Validation

The viewer validates the uploaded RDS before injecting it into the dashboard. A valid `paydata.rds` must contain:

- `metadata`
- `palettes`
- `time_real`
- `plot_index`
- `status_plot_data`
- `clinical_plot_data`
- `marker_plot_data`
- `fish_plain`

Raw source-data RDS files with `status`, `clinical`, `markers`, and `fish` are detected and reported, but they are not enough to recreate the exact dashboard without running CloneTracker payload generation first.
