[BEGIN]

# Shadow CPI — Weekly Reporting (R)

A lightweight R toolkit to track a **CPI proxy** weekly if the official CPI report is delayed or missing. It ingests market-based signals (breakevens), high-frequency energy prices, private rental indices, and wage/producer data, then produces a single **Shadow CPI** composite and a weekly HTML/PDF report.

---

## 1) Features
- Pulls high-frequency proxies (FRED, EIA, Apartment List/Zillow CSVs, etc.)
- Configurable **Shadow CPI** composite with transparent weights
- Clean **weekly HTML report** (optional PDF) with charts & commentary
- One-command run via `{targets}` or `make`; easy to schedule with `cron`

---

## 2) Project Layout

    shadow-cpi/
    ├─ R/
    │  ├─ fetch_fred.R
    │  ├─ fetch_eia.R
    │  ├─ fetch_rentals.R
    │  ├─ fetch_labor_ppi.R
    │  ├─ build_composite.R
    │  └─ utils_plot.R
    ├─ data/
    │  ├─ raw/        # cached raw pulls or vendor CSVs
    │  └─ processed/  # cleaned weekly series
    ├─ report/
    │  ├─ weekly_report.Rmd
    │  └─ output/
    ├─ config.yml
    ├─ _targets.R
    ├─ Makefile
    └─ README.md

---

## 3) Dependencies

    install.packages(c(
      "tidyverse","lubridate","glue","jsonlite","yaml",
      "httr2","fredr","readr","arrow","scales","tsibble",
      "gt","gtExtras","rmarkdown","targets"
    ))
    # Optional for PDF output:
    install.packages("tinytex"); tinytex::install_tinytex()

---

## 4) Configuration (`config.yml`)

    run_day: "Friday"
    timezone: "America/Mexico_City"
    
    fred:
      api_key: "YOUR_FRED_API_KEY"
    
    eia:
      api_key: "YOUR_EIA_API_KEY" # optional (gas/diesel weekly)
    
    sources:
      fred_series:
        "T10YIE": "breakeven_10y"              # 10Y breakeven inflation
        "GASREGW": "us_gas_price"              # Retail gas (weekly)
        "CES0500000003": "avg_hourly_earnings" # AHE total private
        "PPIACO": "ppi_all_commodities"        # PPI all commodities
      rentals:
        apartment_list_csv: "data/raw/apartment_list_rent_index.csv"  # date,value
        zillow_ziori_csv:   "data/raw/zillow_zi_or_i.csv"             # optional, date,value
    
    composite_weights:
      energy: 0.15
      shelter: 0.33
      food: 0.14
      goods_ppi: 0.18
      wages: 0.20
    
    report:
      title: "Shadow CPI — Weekly"
      author: "Research"
      out_dir: "report/output"
      output_html: true
      output_pdf: false

---

## 5) R Scripts (save in `R/`)

### R/fetch_fred.R

    fetch_fred <- function(series_map, fred_key) {
      stopifnot(requireNamespace("fredr", quietly = TRUE))
      fredr::fredr_set_key(fred_key)
      purrr::imap_dfr(series_map, function(alias, series_id) {
        df <- fredr::fredr(series_id = series_id) |>
          dplyr::select(date, value)
        dplyr::mutate(df, series = alias)
      }) |>
        dplyr::arrange(series, date)
    }

### R/fetch_eia.R

    fetch_eia <- function(series_id, eia_key) {
      if (is.null(eia_key) || eia_key == "") return(NULL)
      base <- "https://api.eia.gov/series/"
      req <- httr2::request(base) |>
        httr2::req_url_query(api_key = eia_key, series_id = series_id)
      res <- httr2::req_perform(req) |> httr2::resp_body_json()
      dat <- tibble::as_tibble(res$series[[1]]$data, .name_repair = "minimal")
      names(dat) <- c("date_chr", "value")
      dat |>
        dplyr::mutate(
          date = lubridate::ymd(date_chr),
          series = series_id
        ) |>
        dplyr::select(date, value, series) |>
        dplyr::arrange(date)
    }

### R/fetch_rentals.R

    fetch_rentals <- function(apartment_list_csv = NULL, zillow_csv = NULL) {
      lst <- list()
      if (!is.null(apartment_list_csv) && file.exists(apartment_list_csv)) {
        a <- readr::read_csv(apartment_list_csv, show_col_types = FALSE) |>
          dplyr::mutate(series = "rent_apartment_list")
        lst <- append(lst, list(a))
      }
      if (!is.null(zillow_csv) && file.exists(zillow_csv)) {
        z <- readr::read_csv(zillow_csv, show_col_types = FALSE) |>
          dplyr::mutate(series = "rent_zillow")
        lst <- append(lst, list(z))
      }
      if (length(lst) == 0) return(NULL)
      dplyr::bind_rows(lst) |>
        dplyr::mutate(date = lubridate::as_date(date)) |>
        dplyr::select(date, value, series) |>
        dplyr::arrange(series, date)
    }

### R/fetch_labor_ppi.R

    prep_labor_ppi <- function(fred_df) {
      fred_df |>
        tidyr::pivot_wider(names_from = series, values_from = value) |>
        dplyr::arrange(date) |>
        dplyr::mutate(
          wage_mom = 100*(avg_hourly_earnings / dplyr::lag(avg_hourly_earnings) - 1),
          ppi_mom  = 100*(ppi_all_commodities / dplyr::lag(ppi_all_commodities) - 1)
        ) |>
        dplyr::select(date, wage_mom, ppi_mom)
    }

### R/build_composite.R

    build_shadow_cpi <- function(fred_df, rental_df, weights) {
      fred_wide <- fred_df |>
        tidyr::pivot_wider(names_from = series, values_from = value) |>
        dplyr::arrange(date)
    
      df <- fred_wide |>
        dplyr::transmute(
          date,
          energy_mom = 100*(us_gas_price / dplyr::lag(us_gas_price) - 1),
          goods_mom  = 100*(ppi_all_commodities / dplyr::lag(ppi_all_commodities) - 1),
          wages_mom  = 100*(avg_hourly_earnings / dplyr::lag(avg_hourly_earnings) - 1)
        )
    
      if (!is.null(rental_df)) {
        rent <- rental_df |>
          dplyr::group_by(series) |>
          dplyr::arrange(date) |>
          dplyr::mutate(rent_mom = 100*(value / dplyr::lag(value) - 1)) |>
          dplyr::ungroup() |>
          dplyr::group_by(date) |>
          dplyr::summarise(shelter_mom = mean(rent_mom, na.rm = TRUE), .groups = "drop")
        df <- df |>
          dplyr::left_join(rent, by = "date")
      } else {
        df <- df |>
          dplyr::mutate(shelter_mom = 0)
      }
    
      # Food proxy: fallback to goods PPI unless you add USDA retail series
      df <- df |> dplyr::mutate(food_mom = goods_mom)
    
      # Normalize components with z-scores to stabilize weights
      norm <- function(x) {(x - mean(x, na.rm=TRUE))/sd(x, na.rm=TRUE)}
      out <- df |>
        dplyr::mutate(
          energy_z  = norm(energy_mom),
          shelter_z = norm(shelter_mom),
          food_z    = norm(food_mom),
          goods_z   = norm(goods_mom),
          wages_z   = norm(wages_mom)
        ) |>
        dplyr::mutate(
          shadow_cpi_z =
            weights$energy    * energy_z  +
            weights$shelter   * shelter_z +
            weights$food      * food_z    +
            weights$goods_ppi * goods_z   +
            weights$wages     * wages_z
        ) |>
        dplyr::mutate(
          # Convert z to an index (base = 100 at first non-NA)
          shadow_cpi_idx = {
            z <- shadow_cpi_z
            base <- which(!is.na(z))[1]
            idx <- rep(NA_real_, length(z))
            if (!is.na(base)) {
              idx[base] <- 100
              if (base < length(z)) {
                for (i in (base+1):length(z)) {
                  idx[i] <- idx[i-1] * (1 + (z[i]/50))  # mild scaling; tune
                }
              }
            }
            idx
          }
        )
    
      out
    }

### R/utils_plot.R

    plot_shadow_cpi <- function(df) {
      df |>
        ggplot2::ggplot(ggplot2::aes(date, shadow_cpi_idx)) +
        ggplot2::geom_line() +
        ggplot2::scale_x_date(date_breaks = "3 months", date_labels = "%Y-%m") +
        ggplot2::labs(
          title = "Shadow CPI Index (base=100)",
          x = NULL, y = "Index"
        )
    }

---

## 6) Targets Pipeline (`_targets.R`)

    library(targets)
    library(tarchetypes)
    library(tidyverse)
    library(yaml)
    library(lubridate)
    
    source("R/fetch_fred.R")
    source("R/fetch_eia.R")
    source("R/fetch_rentals.R")
    source("R/fetch_labor_ppi.R")
    source("R/build_composite.R")
    source("R/utils_plot.R")
    
    tar_option_set(packages = c("tidyverse","yaml","lubridate","rmarkdown"))
    
    list(
      tar_target(cfg, yaml::read_yaml("config.yml")),
      tar_target(fred_df,
        fetch_fred(series_map = cfg$sources$fred_series,
                   fred_key   = cfg$fred$api_key)
      ),
      # Optional EIA pulls: add series IDs in config and bind here if used
      # tar_target(eia_gas, fetch_eia("PET.EMM_EPMRR_PTE_NUS_DPG.W", cfg$eia$api_key)),
    
      tar_target(rentals_df,
        fetch_rentals(
          cfg$sources$rentals$apartment_list_csv,
          cfg$sources$rentals$zillow_ziori_csv
        )
      ),
    
      tar_target(labor_ppi, prep_labor_ppi(fred_df)),
    
      tar_target(shadow,
        build_shadow_cpi(
          fred_df   = fred_df,
          rental_df = rentals_df,
          weights   = cfg$composite_weights
        )
      ),
    
      tar_target(report_file,
        rmarkdown::render(
          input  = "report/weekly_report.Rmd",
          output_dir = cfg$report$out_dir,
          knit_root_dir = getwd(),
          params = list(
            shadow  = shadow,
            fred    = fred_df,
            rentals = rentals_df,
            cfg     = cfg
          ),
          envir = new.env()
        ),
        format = "file"
      )
    )

---

## 7) Weekly Report Template (`report/weekly_report.Rmd`)

    ---
    title: "`r params$cfg$report$title`"
    author: "`r params$cfg$report$author`"
    date: "`r format(Sys.Date(), '%B %d, %Y')`"
    output:
      html_document:
        toc: true
        toc_float: true
        df_print: paged
      pdf_document: default
    params:
      shadow: NULL
      fred: NULL
      rentals: NULL
      cfg: NULL
    ---
    
    ```{r setup, include=FALSE}
    knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE)
    library(tidyverse); library(scales); library(gt)
    source("../R/utils_plot.R")
    ```
    
    ## Overview
    This report tracks a weekly **Shadow CPI** composite built from market and high-frequency proxies.
    
    ### Composite (latest)
    ```{r}
    params$shadow |>
      arrange(desc(date)) |>
      slice(1) |>
      gt::gt()
    ```
    
    ### Shadow CPI Index
    ```{r}
    plot_shadow_cpi(params$shadow)
    ```
    
    ### Components (select MoM)
    ```{r}
    params$fred |>
      filter(series %in% c("breakeven_10y","us_gas_price","ppi_all_commodities")) |>
      group_by(series) |>
      arrange(date) |>
      mutate(mom = 100*(value/lag(value)-1)) |>
      ungroup() |>
      ggplot(aes(date, mom)) +
      geom_line() +
      facet_wrap(~series, scales = "free_y") +
      scale_x_date(date_breaks = "3 months", date_labels = "%Y-%m") +
      labs(title = "Key MoM Drivers", x = NULL, y = "MoM %")
    ```
    
    ### Shelter Proxies (if available)
    ```{r}
    if (!is.null(params$rentals)) {
      params$rentals |>
        group_by(series) |>
        arrange(date) |>
        mutate(mom = 100*(value/lag(value)-1)) |>
        ungroup() |>
        ggplot(aes(date, mom)) +
        geom_line() +
        facet_wrap(~series, scales = "free_y") +
        labs(title = "Rental MoM Proxies", x = NULL, y = "MoM %")
    } else {
      cat("No rental data found. Add CSVs in `data/raw/` and set paths in config.yml.")
    }
    ```

---

## 8) Run & Schedule

### One-off run

    R -q -e "targets::tar_make()"

### Makefile

    .PHONY: run report clean
    run:
    	R -q -e "targets::tar_make()"
    report: run
    	@echo 'Report written to report/output/'
    clean:
    	rm -rf data/processed/* report/output/*

### Cron (Linux/macOS)

    # Run every Friday at 10:00 local
    crontab -e
    # m h  dom mon dow  command
    0 10 * * 5 cd /path/to/shadow-cpi && /usr/bin/R -q -e "targets::tar_make()" >> cron.log 2>&1

---

## 9) Notes & Extensions
- Calibrate **weights** in `config.yml` by regressing the composite vs CPI (when available).
- Add **inflation swaps**, **Manheim Used Vehicle Index**, **USDA retail food** series as licensed/vendor data.
- Replace z-score blend with a **Kalman filter** or **dynamic factor model** for a formal state-space approach.
- To enable **PDF**, set `report.output_pdf: true` and ensure `tinytex` is installed.

## 10) Troubleshooting
- **PDF not rendering**: run `tinytex::tlmgr_update(); tinytex::is_tinytex()` and re-knit.
- **Plots showing code**: keep `echo=FALSE` in Rmd chunks.
- **API keys**: prefer environment vars (e.g., `Sys.getenv("FRED_KEY")`) and pass into `config.yml` at runtime if desired.

[END]
