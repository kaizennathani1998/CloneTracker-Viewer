################################################################################
# app.R
# CloneTracker app using paydata.rds with UI aligned to general_clonetracker.Rmd
################################################################################

# Backward-compatibility shims for old ggiraph code
if (!exists("renderggiraph", mode = "function")) {
  renderggiraph <- ggiraph::renderGirafe
}
if (!exists("ggiraphOutput", mode = "function")) {
  ggiraphOutput <- ggiraph::girafeOutput
}
if (!exists("ggiraph", mode = "function")) {
  ggiraph <- ggiraph::girafe
}

renderggiraph <- ggiraph::renderGirafe
ggiraphOutput <- ggiraph::girafeOutput
ggiraph <- ggiraph::girafe

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(patchwork)
  library(ggplot2)
  library(DT)
  library(ggiraph)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(tibble)
  library(htmlwidgets)
  library(htmltools)
  library(glue)
  library(jsonlite)
  library(stringr)
  library(forcats)
  library(fontawesome)
  library(grid)
})

# ------------------------------------------------------------------------------
# Uploaded payload loading
# ------------------------------------------------------------------------------

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

empty_payload <- function() {
  id <- "Upload a CloneTracker RDS"
  time_real <- tibble(
    id = id,
    date_hct = as.Date(Sys.Date()),
    day_first = 0,
    day_final = 1,
    day_last = 1
  )
  
  status_plot_data <- tibble(
    id = id,
    status_data = list(tibble(
      id = id,
      xinitial = 0,
      x2 = 1,
      x1 = list(numeric(0)),
      status = "Alive",
      seg_lab = "Upload a CloneTracker paydata.rds or payload.rds to begin.",
      initial_lab = "No payload loaded",
      hct_lab = list(character(0)),
      lfu_lab = "No payload loaded"
    ))
  )
  
  list(
    metadata = list(
      payload_version = "viewer-empty",
      day_zero_event = "hct",
      fish_data_available = FALSE
    ),
    palettes = list(
      event_type = setNames("#94d2bd", "No Data"),
      status_line = c("#8aa1a8"),
      status = c("First Record" = "#d7e8e0", HCT = "#ffd166", Alive = "#06d6a0", Deceased = "#ef476f"),
      specimen = c(BMA = "#94d2bd", PB = "#ae2012"),
      donor = c(Patient = "black", Donor = "red")
    ),
    time_real = time_real,
    plot_index = tibble(id = id, key = "Status", type = "status", ybrks = 1L),
    status_plot_data = status_plot_data,
    clinical_plot_data = tibble(id = character(), key = character(), data = list()),
    marker_plot_data = tibble(id = character(), key = character(), data = list()),
    fish_plain = NA
  )
}

required_paydata_components <- c(
  "metadata",
  "palettes",
  "time_real",
  "plot_index",
  "status_plot_data",
  "clinical_plot_data",
  "marker_plot_data",
  "fish_plain"
)

required_source_components <- c("status", "clinical", "markers", "fish")

is_paydata_payload <- function(x) {
  is.list(x) && all(required_paydata_components %in% names(x))
}

is_source_payload <- function(x) {
  is.list(x) && all(required_source_components %in% names(x))
}

is_legacy_rendered_payload <- function(x) {
  is.list(x) && all(c("time_real", "figs", "fish_info") %in% names(x))
}

validate_payload <- function(x) {
  if (is_paydata_payload(x)) {
    missing <- setdiff(required_paydata_components, names(x))
    return(list(valid = length(missing) == 0, type = "paydata", missing = missing))
  }
  
  if (is_source_payload(x)) {
    return(list(
      valid = FALSE,
      type = "source-data",
      missing = character(0),
      message = paste(
        "This RDS contains raw source-data components (status, clinical, markers, fish).",
        "CloneTracker Viewer needs paydata.rds for exact app rendering."
      )
    ))
  }
  
  if (is_legacy_rendered_payload(x)) {
    return(list(
      valid = FALSE,
      type = "payload",
      missing = c("status", "clinical", "markers", "fish"),
      message = paste(
        "This looks like the legacy rendered payload.rds (time_real, figs, fish_info).",
        "CloneTracker Viewer needs paydata.rds because the standalone app rebuilds the exact dashboard from plain plotting data."
      )
    ))
  }
  
  list(
    valid = FALSE,
    type = "unknown",
    missing = required_paydata_components,
    message = "Uploaded RDS is not a recognized CloneTracker paydata payload."
  )
}

initial_dta <- empty_payload()
initial_sample_id <- initial_dta$time_real$id[[1]]

# Vector of all possible events
event_factors <- c(
  "HCT",
  "TREATMENT",
  "IMAGING",
  "STAGING",
  "INFECTION",
  "OTHER ADVERSE EVENT",
  "LYMPHODEPLETION",
  "CELL THERAPY",
  "GVHD",
  "ACUTE GVHD",
  "CHRONIC GVHD",
  "IMMUNOSUPPRESSION",
  "CRS OR ICANS TREATMENT",
  "OTHER RX OF INTEREST"
)

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------

hex_bw <- function(hex_code) {
  myrgb <- as.integer(col2rgb(hex_code))
  rgb_conv <- lapply(myrgb, function(x) {
    i <- x / 255
    if (i <= 0.03928) {
      i <- i / 12.92
    } else {
      i <- ((i + 0.055) / 1.055) ^ 2.4
    }
    i
  })
  rgb_calc <- (0.2126 * rgb_conv[[1]]) + (0.7152 * rgb_conv[[2]]) + (0.0722 * rgb_conv[[3]])
  if (rgb_calc > 0.179) "#000000" else "#ffffff"
}

theme_clonetracker <- function(txt_size = 10) {
  theme_void() +
    theme(
      panel.background = element_rect(
        color = "#d7e8e0",
        fill = "#f8fcfb"
      ),
      panel.grid = element_line(
        color = "#dcebe4",
        linewidth = 0.35
      ),
      legend.text = element_text(
        size = txt_size,
        color = "#24414b"
      ),
      legend.title = element_text(
        size = txt_size + 1,
        face = "bold",
        color = "#0f2f38"
      ),
      legend.position = "right",
      axis.text.y = element_text(
        size = txt_size,
        hjust = 1,
        color = "#375760"
      ),
      axis.text.x = element_text(
        color = "#375760"
      ),
      axis.title.x = element_text(
        color = "#0f2f38"
      ),
      axis.title.y = element_blank(),
      axis.ticks.length = grid::unit(0.05, "cm"),
      strip.text.y.left = element_text(
        angle = 0,
        hjust = 1,
        face = "bold",
        size = txt_size,
        color = "#0f2f38"
      ),
      strip.switch.pad.grid = grid::unit(0.25, "cm"),
      strip.placement = "outside",
      plot.title = element_text(color = "#0f2f38", face = "bold"),
      plot.margin = margin(6, 8, 6, 8)
    )
}

# ------------------------------------------------------------------------------
# Plot builders from paydata.rds
# ------------------------------------------------------------------------------

build_status_plot <- function(df, pal, dt, date_hct, t_rng, tx_sz, cb, line_sz = 3, pt_sz = 4) {
  p <- ggplot(df) +
    facet_grid(
      switch = "y",
      "Patient" ~ .
    ) +
    geom_segment_interactive(
      aes(x = xinitial, xend = x2, y = id, yend = id, tooltip = seg_lab),
      color = pal$status_line,
      lineend = "round",
      show.legend = FALSE,
      linewidth = line_sz
    ) +
    geom_point_interactive(
      data = bind_rows(
        select(df, x = xinitial, id, pt_lab = initial_lab) %>% mutate(status = "First Record"),
        select(df, x = x2, status, id, pt_lab = lfu_lab)
      ) %>% mutate(status = factor(status, names(pal$status))),
      aes(x = x, y = id, fill = status, tooltip = pt_lab),
      size = pt_sz,
      pch = 21
    ) +
    geom_point_interactive(
      data = select(df, x = x1, id, pt_lab = hct_lab) %>%
        mutate(status = "HCT") %>%
        unnest(c(x, pt_lab)) %>%
        mutate(status = factor(status, names(pal$status))),
      aes(x = x, y = id, fill = status, tooltip = pt_lab),
      size = pt_sz,
      pch = 21
    ) +
    scale_fill_manual(
      name = "Status",
      values = pal$status,
      limits = force
    ) +
    scale_x_continuous(
      sec.axis = sec_axis(
        transform = identity,
        name = if (dt) "Date" else "Relative day",
        labels = function(x) {
          if (!dt) return(x)
          x + date_hct
        }
      )
    ) +
    coord_cartesian(xlim = t_rng) +
    theme_clonetracker(txt_size = tx_sz) +
    theme(
      axis.text.y = element_blank(),
      axis.text.x.top = element_text(size = tx_sz),
      axis.text.x.bottom = if (length(cb) == 0) {
        element_text(size = tx_sz)
      } else {
        element_blank()
      },
      strip.text.y.left = element_blank(),
      axis.title.x.top = element_text(size = tx_sz + 1, face = "bold"),
      axis.title.x.bottom = element_blank(),
      plot.margin = grid::unit(c(0, 0, 0.03, 0.1), "in")
    ) +
    guides(fill = guide_legend(override.aes = list(size = pt_sz * 2)))
  
  p
}

build_clinical_plot <- function(df, pal, t_rng, tx_sz, line_sz = 3, pt_sz = 4, show_bottom_axis = FALSE) {
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  df2 <- bind_rows(
    df %>% select(event, event_type, x = x1, seg_lab),
    df %>% filter(x1 != x2) %>% select(event, event_type, x = x2, seg_lab)
  )
  
  ggplot(df) +
    facet_grid(
      switch = "y",
      event ~ .,
      labeller = labeller(event = label_wrap_gen(11))
    ) +
    scale_y_discrete(limits = levels(df$event_type)) +
    geom_segment_interactive(
      data = filter(df, x1 != x2),
      aes(x = x1, xend = x2, y = event_type, yend = event_type, tooltip = seg_lab),
      color = pal$status_line,
      lineend = "round",
      show.legend = FALSE,
      linewidth = line_sz
    ) +
    geom_point_interactive(
      data = df2,
      aes(x = x, y = event_type, fill = event, tooltip = seg_lab),
      show.legend = FALSE,
      size = pt_sz,
      pch = 21
    ) +
    scale_fill_manual(
      values = pal$event[levels(df$event)],
      limits = force
    ) +
    coord_cartesian(xlim = t_rng) +
    theme_clonetracker(txt_size = tx_sz) +
    theme(
      axis.ticks.length.x = grid::unit(0, "cm"),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      axis.text.x = if (show_bottom_axis) element_text(size = tx_sz) else element_blank(),
      plot.margin = grid::unit(c(0, 0, 0.03, 0.1), "in")
    )
}

build_marker_plot <- function(df, pal, yb, t_rng, tx_sz, pt_sz = 4, show_bottom_axis = FALSE) {
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  out <- ggplot(df, aes(x = x, y = value, fill = specimen)) +
    facet_grid(
      marker ~ .,
      labeller = labeller(marker = label_wrap_gen(11)),
      switch = "y"
    ) +
    scale_y_continuous(breaks = yb, expand = expansion(mult = 0.2))
  
  if (nrow(df) > 1) out <- out + geom_line()
  
  out +
    geom_point_interactive(
      aes(fill = specimen, tooltip = pt_lab),
      pch = 21,
      size = pt_sz,
      show.legend = TRUE
    ) +
    scale_fill_manual(
      name = "Specimen",
      drop = FALSE,
      values = pal$specimen[levels(df$specimen)]
    ) +
    guides(fill = guide_legend(override.aes = list(size = pt_sz * 2))) +
    coord_cartesian(xlim = t_rng) +
    theme_clonetracker(txt_size = tx_sz) +
    theme(
      axis.ticks.length.x = grid::unit(0, "cm"),
      axis.text.x = if (show_bottom_axis) element_text(size = tx_sz) else element_blank(),
      plot.margin = grid::unit(c(0, 0, 0.03, 0.1), "in")
    )
}

build_fish_plot <- function(fish_row, pal, t_rng, tx_sz, lab_buffer, lab_txt_size, lab_pt_size) {
  fish_plot_data <- fish_row$fish_plot_data[[1]]
  fish_timepoints <- fish_row$fish_timepoints[[1]]
  fish_palette <- fish_row$fish_palette[[1]]
  prev_labels <- fish_row$prev_labels[[1]]
  
  pd_lab <- prev_labels %>%
    mutate(
      y = y * 100,
      y = case_when(
        y >= (100 - lab_buffer) ~ 100 - lab_buffer,
        y <= (0 + lab_buffer) ~ 0 + lab_buffer,
        TRUE ~ y
      )
    )
  
  ggplot(fish_plot_data, aes(x = x, y = y)) +
    facet_grid(
      switch = "y",
      "Clonal\nPrevalence" ~ .
    ) +
    geom_polygon_interactive(
      aes(fill = clone_id, data_id = clone_id),
      color = NA
    ) +
    geom_vline(
      data = data.frame(x = fish_timepoints),
      aes(xintercept = x),
      linewidth = 1,
      color = "white",
      alpha = 0.8
    ) +
    geom_point_interactive(
      data = pd_lab,
      aes(data_id = clone_id),
      color = "white",
      size = lab_pt_size,
      alpha = 0
    ) +
    geom_text_interactive(
      data = pd_lab,
      aes(label = lab, data_id = clone_id),
      size = lab_txt_size,
      color = "black",
      alpha = 0
    ) +
    scale_x_continuous(breaks = fish_timepoints) +
    scale_y_continuous(expand = expansion(mult = 0)) +
    scale_fill_manual(
      name = "Clone ID",
      values = fish_palette[levels(fish_plot_data$clone_id)],
      limits = force
    ) +
    coord_cartesian(xlim = t_rng) +
    theme_clonetracker(txt_size = tx_sz) +
    theme(
      axis.text.y = element_blank(),
      panel.grid = element_blank(),
      plot.margin = grid::unit(c(0, 0, 0.03, 0.1), "in")
    )
}

build_tree_plot <- function(fish_row, pal, txt_size) {
  tree_nodes <- fish_row$tree_data[[1]]$nodes
  tree_edges <- fish_row$tree_data[[1]]$edges
  fish_palette <- fish_row$fish_palette[[1]]
  
  p <- ggplot(tree_edges) +
    geom_segment(
      aes(x = x, xend = xend, y = y, yend = yend, color = donor)
    ) +
    geom_point(
      data = tree_nodes,
      aes(x = x, y = y, fill = clone_id, color = donor),
      pch = 21,
      size = 4.5,
      show.legend = FALSE
    ) +
    geom_point_interactive(
      data = tree_nodes,
      aes(x = x, y = y, tooltip = lab, data_id = clone_id),
      color = "white",
      alpha = 0,
      size = 3,
      show.legend = FALSE
    ) +
    scale_fill_manual(
      name = "Clone ID",
      values = fish_palette[levels(tree_nodes$clone_id)],
      limits = force
    ) +
    scale_color_manual(
      name = "Source",
      values = pal$donor[levels(tree_edges$donor)],
      limits = force
    ) +
    theme_void() +
    theme(axis.text.x = element_text(size = 8, face = "bold")) +
    guides(color = guide_legend(override.aes = list(linewidth = 3))) +
    theme_clonetracker(txt_size) +
    theme(
      axis.text.y = element_blank(),
      panel.grid = element_blank(),
      plot.margin = grid::unit(c(0, 0.1, 0, 0), "in")
    )
  
  p <- p +
    geom_text(
      aes(
        y = max(tree_edges$y, na.rm = TRUE),
        x = median(c(
          min(c(tree_edges$x, tree_edges$xend), na.rm = TRUE),
          max(c(tree_edges$x, tree_edges$xend), na.rm = TRUE)
        )),
        label = "Clonal\nPhylogeny"
      ),
      nudge_y = 0.3,
      size = (txt_size - 3) * 5 / 14,
      fontface = "bold",
      inherit.aes = FALSE
    )
  
  p
}

build_vaf_plot <- function(fish_row, idm, pal, tx_sz, t_rng) {
  vaf_long <- fish_row$vaf_long[[1]]
  fish_timepoints <- fish_row$fish_timepoints[[1]]
  fish_palette <- fish_row$fish_palette[[1]]
  timepoint_sources <- fish_row$timepoint_sources[[1]]
  
  df <- vaf_long %>% filter(id_mut == idm)
  if (nrow(df) == 0) return(NULL)
  
  xt_colors <- unname(pal$specimen[timepoint_sources])
  lfill <- fish_palette[unique(df$clone_id)]
  txtco <- hex_bw(lfill[1])
  
  df2 <- df %>%
    select(gene, x = timepoint, y = label_y, VAF)
  
  ggplot(df2, aes(x = x, y = y)) +
    facet_grid(
      "Mutation\nVAF" ~ .,
      switch = "y"
    ) +
    geom_vline(
      xintercept = fish_timepoints,
      linewidth = 1,
      color = "white",
      alpha = 0.8
    ) +
    geom_label(
      aes(label = VAF),
      fill = lfill[1],
      color = txtco,
      alpha = 0.8
    ) +
    scale_x_continuous(breaks = fish_timepoints) +
    scale_y_discrete(expand = expansion(mult = 0.2)) +
    xlab("Relative day") +
    coord_cartesian(xlim = t_rng) +
    theme_clonetracker(txt_size = tx_sz) +
    theme(
      axis.text.y = element_text(size = tx_sz),
      axis.text.x = element_text(size = tx_sz, face = "bold", color = xt_colors),
      axis.title.x = element_text(size = tx_sz + 1, face = "bold"),
      panel.grid = element_blank(),
      plot.margin = grid::unit(c(0.03, 0, 0, 0.1), "in")
    )
}

estimate_plot_height <- function(rh, has_fish, fig_height_adjust = 0) {
  base_px <- 220
  per_unit_px <- 160
  fish_px <- if (isTRUE(has_fish)) 430 else 0
  adjust_px <- fig_height_adjust * 45
  
  max(
    900,
    ceiling(base_px + sum(rh) * per_unit_px + fish_px + adjust_px)
  )
}

get_time_window <- function(dta, sample_id) {
  this_time <- dta$time_real %>% filter(id == sample_id)
  max_day <- max(c(this_time$day_final[[1]], this_time$day_last[[1]]))

  list(
    slider_min = this_time$day_first[[1]],
    slider_max = max_day,
    value = c(this_time$day_first[[1]], max_day),
    baseline = as.Date(this_time$date_hct[[1]])
  )
}

get_available_timepoints <- function(dta, sample_id) {
  this_time <- dta$time_real %>% filter(id == sample_id)
  baseline <- as.Date(this_time$date_hct[[1]])

  marker_points <- dta$marker_plot_data %>%
    filter(id == sample_id) %>%
    pull(data) %>%
    purrr::map(~ .x$x) %>%
    unlist(use.names = FALSE)

  fish_points <- numeric(0)
  if (isTRUE(dta$metadata$fish_data_available) && !is.atomic(dta$fish_plain)) {
    fish_row <- dta$fish_plain %>% filter(id == sample_id)
    if (nrow(fish_row) > 0) {
      fish_points <- fish_row$fish_timepoints[[1]]
    }
  }

  points <- sort(unique(as.numeric(c(marker_points, fish_points))))
  points <- points[is.finite(points)]

  if (length(points) == 0) {
    fallback <- get_time_window(dta, sample_id)
    points <- sort(unique(fallback$value))
  }

  labels <- paste0(format(baseline + points, "%d/%m/%Y"), " (Day ", points, ")")

  list(
    points = points,
    labels = labels,
    baseline = baseline
  )
}

extract_reference_dates <- function(sample_id, source_data = NULL, dta = NULL) {
  diagnosis_date <- as.Date(NA)
  hct_date <- as.Date(NA)

  if (!is.null(source_data$clinical)) {
    diagnosis_rows <- source_data$clinical %>%
      filter(
        id == sample_id,
        event == "STAGING",
        str_detect(event_type, regex("diagnosis", ignore_case = TRUE))
      ) %>%
      mutate(reference_date = coalesce(as.Date(date_start), as.Date(date_stop))) %>%
      filter(!is.na(reference_date)) %>%
      arrange(reference_date)

    if (nrow(diagnosis_rows) > 0) {
      diagnosis_date <- diagnosis_rows$reference_date[[1]]
    }
  }

  if (!is.null(source_data$status) && "date_hct" %in% names(source_data$status)) {
    hct_rows <- source_data$status %>%
      filter(id == sample_id) %>%
      mutate(date_hct = as.Date(date_hct)) %>%
      filter(!is.na(date_hct)) %>%
      arrange(date_hct)

    if (nrow(hct_rows) > 0) {
      hct_date <- hct_rows$date_hct[[1]]
    }
  }

  if (is.na(hct_date) && !is.null(source_data$clinical)) {
    hct_rows <- source_data$clinical %>%
      filter(id == sample_id, event == "HCT") %>%
      mutate(reference_date = coalesce(as.Date(date_start), as.Date(date_stop))) %>%
      filter(!is.na(reference_date)) %>%
      arrange(reference_date)

    if (nrow(hct_rows) > 0) {
      hct_date <- hct_rows$reference_date[[1]]
    }
  }

  if (is.na(hct_date) && !is.null(dta)) {
    hct_rows <- dta$time_real %>%
      filter(id == sample_id) %>%
      mutate(date_hct = as.Date(date_hct))

    if (nrow(hct_rows) > 0) {
      hct_date <- hct_rows$date_hct[[1]]
    }
  }

  list(diagnosis = diagnosis_date, hct = hct_date)
}

shift_day_labels <- function(text, shift_days) {
  if (length(text) == 0 || all(is.na(text)) || shift_days == 0) {
    return(text)
  }

  convert_matches <- function(x, pattern, replacer) {
    stringr::str_replace_all(x, pattern, replacer)
  }

  vapply(text, function(x) {
    if (is.na(x)) return(x)

    updated <- convert_matches(
      x,
      regex("(from\\s+day\\s*)([-+]?\\d+)(\\s+to\\s*\\n?\\s*)([-+]?\\d+)", ignore_case = TRUE),
      function(match) {
        parts <- stringr::str_match(match, regex("(from\\s+day\\s*)([-+]?\\d+)(\\s+to\\s*\\n?\\s*)([-+]?\\d+)", ignore_case = TRUE))
        paste0(parts[, 2], as.integer(parts[, 3]) + shift_days, parts[, 4], as.integer(parts[, 5]) + shift_days)
      }
    )

    convert_matches(
      updated,
      regex("(day\\s*\\n?\\s*)([-+]?\\d+)", ignore_case = TRUE),
      function(match) {
        parts <- stringr::str_match(match, regex("(day\\s*\\n?\\s*)([-+]?\\d+)", ignore_case = TRUE))
        paste0(parts[, 2], as.integer(parts[, 3]) + shift_days)
      }
    )
  }, character(1), USE.NAMES = FALSE)
}

build_summary_card <- function(title, value, icon_name) {
  div(
    class = "summary-card",
    div(
      class = "summary-card-head",
      span(class = "summary-label", title),
      icon(icon_name, class = "summary-icon")
    ),
    div(class = "summary-value", value)
  )
}

build_insight_card <- function(title, body, tone = "default") {
  div(
    class = paste("insight-card", paste0("insight-", tone)),
    div(class = "insight-title", title),
    div(class = "insight-body", body)
  )
}

build_focus_card <- function(title, body) {
  div(
    class = "focus-card",
    div(class = "focus-title", title),
    div(class = "focus-body", body)
  )
}

build_clinical_summary_item <- function(label, body, tone = "default") {
  div(
    class = paste("clinical-summary-item", paste0("clinical-summary-", tone)),
    div(class = "clinical-summary-label", label),
    div(class = "clinical-summary-body", body)
  )
}

plot_main_fig <- function(f_s_c_m, f_f, f_v, f_t, rel_ht, cp_w, fish_ht, v_ht, lb) {
  f_sp <- replicate(length(f_s_c_m), plot_spacer(), simplify = FALSE)
  wrap_plots(
    c(f_s_c_m, list(f_f, f_v), f_sp, list(f_t), f_sp[1]),
    ncol = 2,
    byrow = FALSE,
    widths = c(1, cp_w),
    heights = c(rel_ht, fish_ht, v_ht),
    guides = "collect"
  ) &
    theme(
      legend.position = "bottom",
      legend.direction = "vertical",
      legend.box.margin = margin(lb, 0.5, 0, 0.5, "in")
    )
}

plot_main_fig_clinical <- function(f_s_c_m, rel_ht, cp_w, fish_ht, v_ht, lb) {
  f_sp <- replicate(length(f_s_c_m), plot_spacer(), simplify = FALSE)
  wrap_plots(
    c(f_s_c_m, f_sp, f_sp[1]),
    ncol = 2,
    byrow = FALSE,
    widths = c(1, cp_w),
    heights = c(rel_ht, fish_ht, v_ht),
    guides = "collect"
  ) &
    theme(
      legend.position = "bottom",
      legend.direction = "vertical",
      legend.box.margin = margin(lb, 0.5, 0, 0.5, "in")
    )
}

# ------------------------------------------------------------------------------
# UI
# ------------------------------------------------------------------------------

initial_reference_dates <- extract_reference_dates(initial_sample_id, NULL, initial_dta)
initial_reference <- if (!is.na(initial_reference_dates$diagnosis)) "diagnosis" else "hct"

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        background:
          radial-gradient(circle at top right, rgba(31, 196, 149, 0.08), transparent 26%),
          linear-gradient(180deg, #edf4f3 0%, #f5f9f8 100%);
        color: #14313a;
        font-family: 'Avenir Next', 'Segoe UI', sans-serif;
      }

      .dashboard-title {
        margin-top: 0;
        margin-bottom: 8px;
        font-weight: 700;
        color: #082730;
        letter-spacing: -0.03em;
      }

      .section-title {
        margin-top: 0;
        margin-bottom: 10px;
        font-weight: 700;
        color: #082730;
      }

      .content-card {
        background: rgba(255, 255, 255, 0.94);
        border: 1px solid rgba(11, 91, 99, 0.10);
        border-radius: 22px;
        padding: 18px;
        margin-bottom: 18px;
        box-shadow: 0 18px 40px rgba(10, 34, 42, 0.08);
      }

      .hero-brief {
        background:
          radial-gradient(circle at top right, rgba(31, 196, 149, 0.10), transparent 28%),
          linear-gradient(180deg, rgba(255, 255, 255, 0.96), rgba(244, 250, 248, 0.98));
        border: 1px solid rgba(11, 91, 99, 0.10);
        border-radius: 24px;
        padding: 20px 22px;
        margin-bottom: 18px;
        box-shadow: 0 16px 34px rgba(10, 34, 42, 0.07);
      }

      .hero-brief h3 {
        margin: 0 0 8px;
        color: #082730;
        font-size: 24px;
        letter-spacing: -0.03em;
      }

      .hero-brief-layout {
        display: grid;
        grid-template-columns: minmax(280px, 0.38fr) minmax(0, 1fr);
        gap: 18px;
        align-items: start;
        margin-top: 14px;
      }

      .hero-summary-panel {
        background: rgba(255, 255, 255, 0.84);
        border: 1px solid rgba(11, 91, 99, 0.08);
        border-radius: 18px;
        padding: 16px;
      }

      .hero-summary-title {
        color: #0a3440;
        font-size: 12px;
        font-weight: 800;
        text-transform: uppercase;
        letter-spacing: 0.10em;
        margin-bottom: 12px;
      }

      .hero-summary-metrics {
        display: grid;
        grid-template-columns: repeat(3, minmax(0, 1fr));
        gap: 10px;
      }

      .hero-summary-metric {
        background: rgba(244, 250, 248, 0.92);
        border: 1px solid rgba(11, 91, 99, 0.08);
        border-radius: 14px;
        padding: 12px 14px;
      }

      .hero-summary-metric + .hero-summary-metric {
        margin-top: 0;
      }

      .hero-summary-label {
        color: #51707a;
        font-size: 11px;
        font-weight: 800;
        text-transform: uppercase;
        letter-spacing: 0.08em;
        margin-bottom: 6px;
      }

      .hero-summary-value {
        color: #082730;
        font-size: 24px;
        font-weight: 700;
        line-height: 1.1;
      }

      .hero-summary-subtext {
        margin-top: 6px;
        color: #5b747d;
        line-height: 1.5;
        font-size: 12px;
      }

      .clinical-summary-grid {
        display: grid;
        gap: 12px;
      }

      .clinical-summary-item {
        border-radius: 16px;
        padding: 14px 16px;
        border: 1px solid rgba(11, 91, 99, 0.08);
        background: rgba(255, 255, 255, 0.82);
      }

      .clinical-summary-label {
        color: #0a3440;
        font-size: 12px;
        font-weight: 800;
        text-transform: uppercase;
        letter-spacing: 0.10em;
        margin-bottom: 6px;
      }

      .clinical-summary-body {
        color: #3f5e68;
        line-height: 1.7;
        font-size: 14px;
      }

      .clinical-summary-critical {
        background: linear-gradient(180deg, rgba(255, 247, 232, 0.96), rgba(255, 252, 244, 0.98));
      }

      .clinical-summary-evolution {
        background: linear-gradient(180deg, rgba(238, 251, 247, 0.98), rgba(250, 254, 252, 0.98));
      }

      .clinical-summary-context {
        background: linear-gradient(180deg, rgba(244, 249, 251, 0.98), rgba(251, 253, 254, 0.98));
      }

      .sidebar-summary-panel {
        background: rgba(255, 255, 255, 0.94);
        border: 1px solid rgba(11, 91, 99, 0.10);
        border-radius: 20px;
        padding: 16px;
        margin-top: 18px;
        box-shadow: 0 12px 24px rgba(10, 34, 42, 0.05);
      }

      .sidebar-summary-title {
        color: #082730;
        font-size: 13px;
        font-weight: 800;
        letter-spacing: 0.12em;
        text-transform: uppercase;
        margin-bottom: 12px;
      }

      .sidebar-summary-card {
        background: rgba(244, 250, 248, 0.88);
        border: 1px solid rgba(11, 91, 99, 0.08);
        border-radius: 16px;
        padding: 14px;
        margin-bottom: 10px;
      }

      .sidebar-summary-label {
        color: #51707a;
        font-size: 12px;
        font-weight: 700;
        text-transform: uppercase;
        letter-spacing: 0.08em;
        margin-bottom: 6px;
      }

      .sidebar-summary-value {
        color: #082730;
        font-size: 24px;
        font-weight: 700;
        line-height: 1.1;
      }

      .sidebar-summary-subtext {
        margin-top: 6px;
        color: #5b747d;
        line-height: 1.5;
        font-size: 12px;
      }

      .variant-tag {
        display: inline-flex;
        align-items: center;
        margin-top: 2px;
        margin-bottom: 8px;
        padding: 3px 8px;
        border-radius: 999px;
        background: rgba(31, 196, 149, 0.12);
        border: 1px solid rgba(15, 115, 100, 0.16);
        color: #0b4f46;
        font-size: 10px;
        font-weight: 800;
        letter-spacing: 0.08em;
        text-transform: uppercase;
      }

      .integrated-review-grid {
        display: grid;
        grid-template-columns: minmax(0, 1.9fr) minmax(320px, 0.95fr);
        gap: 18px;
        align-items: start;
      }

      .integrated-panel-head {
        margin-bottom: 14px;
      }

      .integrated-panel-head .section-title {
        margin-bottom: 8px;
      }

      .focus-grid {
        display: grid;
        grid-template-columns: repeat(3, minmax(0, 1fr));
        gap: 16px;
        margin-bottom: 18px;
      }

      .focus-card {
        background: rgba(255, 255, 255, 0.88);
        border: 1px solid rgba(11, 91, 99, 0.08);
        border-radius: 18px;
        padding: 16px 18px;
      }

      .focus-title {
        color: #082730;
        font-size: 15px;
        font-weight: 700;
        margin-bottom: 6px;
      }

      .focus-body {
        color: #54707a;
        line-height: 1.65;
        font-size: 14px;
      }

      .panel-subtitle {
        margin: -4px 0 14px;
        color: #5d7680;
        line-height: 1.65;
      }

      .variant-helper {
        margin: 0 0 14px;
        color: #5d7680;
        line-height: 1.65;
        font-size: 14px;
      }

      .plot-panel {
        overflow-x: auto;
        overflow-y: auto;
        padding: 0;
        background: white;
        height: calc(100vh - 215px);
        max-height: calc(100vh - 215px);
        border: 1px solid rgba(11, 91, 99, 0.10);
        border-radius: 18px;
      }

      .table-panel {
        overflow-x: auto;
        overflow-y: auto;
        height: calc(100vh - 215px);
        max-height: calc(100vh - 215px);
        padding: 0;
        background: white;
        border: 1px solid rgba(11, 91, 99, 0.10);
        border-radius: 18px;
      }

      .summary-label {
        margin: 0;
        font-size: 16px;
        font-weight: 600;
        color: #46616a;
      }

      .summary-card {
        background: rgba(255, 255, 255, 0.96);
        border: 1px solid rgba(11, 91, 99, 0.08);
        border-radius: 20px;
        padding: 16px 18px;
        min-height: 110px;
        margin-bottom: 18px;
        box-shadow: 0 16px 34px rgba(10, 34, 42, 0.07);
      }

      .summary-card-head {
        display: flex;
        align-items: center;
        justify-content: space-between;
        margin-bottom: 10px;
        color: #5b747d;
      }

      .summary-icon {
        font-size: 18px;
        color: #0f7364;
      }

      .summary-value {
        font-size: 30px;
        font-weight: 700;
        line-height: 1.1;
        color: #082730;
      }

      .summary-subtext {
        margin-top: 8px;
        color: #5b747d;
        line-height: 1.6;
        font-size: 13px;
      }

      .nav-tabs {
        margin-bottom: 18px;
      }

      .nav-tabs > li > a {
        border-radius: 999px;
        border: 1px solid rgba(11, 91, 99, 0.10);
        background: rgba(255, 255, 255, 0.8);
        color: #21505b;
        margin-right: 8px;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:focus,
      .nav-tabs > li.active > a:hover {
        background: linear-gradient(135deg, #1fc495, #56d8c3);
        color: #07232c;
        border-color: transparent;
      }

      .btn,
      .form-control {
        border-radius: 14px;
      }

      .sidebar-panel-label {
        color: #082730;
        font-size: 12px;
        font-weight: 800;
        letter-spacing: 0.12em;
        text-transform: uppercase;
        margin-bottom: 10px;
      }

      .slider-selection-note {
        margin: 12px 0 0;
        padding: 14px 15px;
        border-radius: 18px;
        background:
          linear-gradient(180deg, rgba(255, 255, 255, 0.98), rgba(242, 249, 247, 0.98));
        border: 1px solid rgba(11, 91, 99, 0.10);
        box-shadow: 0 14px 28px rgba(10, 34, 42, 0.06);
        color: #264952;
      }

      .slider-note-label {
        font-size: 10px;
        font-weight: 800;
        text-transform: uppercase;
        letter-spacing: 0.12em;
        color: #51707a;
        margin-bottom: 6px;
      }

      .slider-note-range {
        font-size: 14px;
        font-weight: 700;
        line-height: 1.45;
        color: #082730;
      }

      .slider-note-meta {
        margin-top: 8px;
        display: inline-flex;
        align-items: center;
        gap: 8px;
        flex-wrap: wrap;
      }

      .slider-note-badge {
        display: inline-flex;
        align-items: center;
        padding: 4px 10px;
        border-radius: 999px;
        background: rgba(31, 196, 149, 0.12);
        border: 1px solid rgba(15, 115, 100, 0.16);
        color: #0b4f46;
        font-size: 11px;
        font-weight: 800;
        letter-spacing: 0.04em;
      }

      .slider-note-meta-text {
        font-size: 12px;
        color: #537079;
      }

      details.advanced-controls {
        margin-top: 18px;
        border: 1px solid rgba(11, 91, 99, 0.10);
        border-radius: 18px;
        background: rgba(255, 255, 255, 0.88);
        box-shadow: 0 12px 24px rgba(10, 34, 42, 0.04);
        overflow: hidden;
      }

      details.advanced-controls[open] {
        background: rgba(255, 255, 255, 0.96);
      }

      details.advanced-controls summary {
        cursor: pointer;
        color: #082730;
        font-weight: 700;
        margin-bottom: 0;
        padding: 14px 16px;
        list-style: none;
        display: flex;
        align-items: center;
        justify-content: space-between;
        transition: background 0.18s ease, color 0.18s ease;
      }

      details.advanced-controls summary::-webkit-details-marker {
        display: none;
      }

      details.advanced-controls summary:hover {
        background: rgba(244, 250, 248, 0.95);
      }

      .advanced-summary-copy {
        display: flex;
        flex-direction: column;
        gap: 3px;
      }

      .advanced-summary-title {
        font-size: 14px;
        font-weight: 800;
        letter-spacing: 0.01em;
      }

      .advanced-summary-subtitle {
        font-size: 11px;
        color: #5b747d;
        font-weight: 500;
      }

      .advanced-summary-arrow {
        width: 28px;
        height: 28px;
        display: inline-flex;
        align-items: center;
        justify-content: center;
        border-radius: 999px;
        background: rgba(31, 196, 149, 0.12);
        color: #0b4f46;
        font-size: 15px;
        transition: transform 0.18s ease;
      }

      details.advanced-controls[open] .advanced-summary-arrow {
        transform: rotate(180deg);
      }

      .advanced-controls-body {
        padding: 0 16px 16px;
        border-top: 1px solid rgba(11, 91, 99, 0.08);
      }

      .advanced-plot-actions {
        display: flex;
        justify-content: flex-end;
        margin: 14px 0 10px;
      }

      .advanced-plot-actions .btn {
        border-radius: 999px;
        padding: 6px 14px;
      }

      .advanced-controls-body .checkbox {
        margin-top: 10px;
      }

      .btn-default {
        border-color: rgba(11, 91, 99, 0.12);
        color: #184550;
      }

      .btn-primary,
      .manual-date-btn {
        background: linear-gradient(135deg, #1fc495, #56d8c3);
        border-color: transparent;
        color: #07232c;
        font-weight: 700;
      }

      .well,
      .form-control,
      .selectize-input {
        border-color: rgba(11, 91, 99, 0.12);
        box-shadow: none;
      }

      .irs-grid-text,
      .irs-from,
      .irs-to,
      .irs-single {
        color: #184550;
      }

      .irs-grid-text.is-baseline-zero {
        color: #0b4f46 !important;
        font-weight: 800;
        background: linear-gradient(135deg, rgba(31, 196, 149, 0.18), rgba(86, 216, 195, 0.24));
        border: 1px solid rgba(15, 115, 100, 0.28);
        border-radius: 999px;
        padding: 2px 8px;
        transform: translateX(-50%);
        box-shadow: 0 8px 18px rgba(15, 115, 100, 0.12);
      }

      .time-slider-anchor {
        position: absolute;
        top: 22px;
        width: 0;
        height: 40px;
        pointer-events: none;
        z-index: 3;
      }

      .time-slider-anchor::before {
        content: '';
        position: absolute;
        left: -1px;
        top: 0;
        width: 2px;
        height: 30px;
        border-radius: 999px;
        background: linear-gradient(180deg, rgba(11, 79, 70, 0.96), rgba(31, 196, 149, 0.82));
        box-shadow: 0 0 0 4px rgba(31, 196, 149, 0.12);
      }

      .time-slider-anchor::after {
        content: attr(data-label);
        position: absolute;
        left: 50%;
        top: -14px;
        transform: translateX(-50%);
        white-space: nowrap;
        color: #0b4f46;
        font-size: 11px;
        font-weight: 800;
        letter-spacing: 0.08em;
        text-transform: uppercase;
        background: rgba(255, 255, 255, 0.96);
        border: 1px solid rgba(15, 115, 100, 0.22);
        border-radius: 999px;
        padding: 2px 8px;
        box-shadow: 0 8px 18px rgba(15, 115, 100, 0.10);
      }

      @media (max-width: 1200px) {
        .plot-panel,
        .table-panel {
          height: auto;
          max-height: none;
        }

        .insight-grid,
        .focus-grid,
        .hero-brief-layout,
        .integrated-review-grid {
          grid-template-columns: 1fr;
        }

        .hero-summary-metrics {
          grid-template-columns: 1fr;
        }
      }

      .container-fluid {
        max-width: 100%;
      }
    ")),
    tags$script(HTML("
      function highlightTimelineZeroTick(id, anchor, label) {
        var input = document.getElementById(id);
        if (!input) return;
        var wrapper = input.parentElement;
        if (!wrapper) return;

        var ticks = wrapper.querySelectorAll('.irs-grid-text');
        ticks.forEach(function(tick) {
          tick.classList.remove('is-baseline-zero');
          if (tick.textContent && Number(tick.textContent.trim()) === Number(anchor)) {
            tick.classList.add('is-baseline-zero');
          }
        });

        var existingMarker = wrapper.querySelector('.time-slider-anchor');
        if (existingMarker) existingMarker.remove();

        var slider = wrapper.querySelector('.irs');
        var line = wrapper.querySelector('.irs-line');
        var minInput = wrapper.querySelector('.js-from');
        var maxInput = wrapper.querySelector('.js-to');
        if (!slider || !line || !minInput || !maxInput) return;

        var min = Number(input.getAttribute('data-min'));
        var max = Number(input.getAttribute('data-max'));
        if (!Number.isFinite(min) || !Number.isFinite(max) || !Number.isFinite(anchor) || anchor < min || anchor > max) return;

        var ratio = (anchor - min) / (max - min);
        var marker = document.createElement('div');
        marker.className = 'time-slider-anchor';
        marker.style.left = (line.offsetLeft + line.offsetWidth * ratio) + 'px';
        marker.setAttribute('data-label', label || 'Day 0');
        slider.appendChild(marker);
      }

      document.addEventListener('DOMContentLoaded', function() {
        setTimeout(function() { highlightTimelineZeroTick('time_real', 0, 'Day 0'); }, 250);
      });

      Shiny.addCustomMessageHandler('highlightTimelineZeroTick', function(message) {
        setTimeout(function() {
          highlightTimelineZeroTick(message.id, message.anchor, message.label);
        }, 100);
      });
    "))
  ),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      div(class = "sidebar-panel-label", "Payload Upload"),
      fileInput(
        "payload_file",
        "CloneTracker RDS",
        accept = c(".rds", ".RDS")
      ),
      uiOutput("payloadStatus"),
      hr(),
      div(class = "sidebar-panel-label", "Patient Selection"),
      selectInput(
        "ii",
        "Patient ID",
        choices = setNames(initial_dta$time_real$id, initial_dta$time_real$id),
        selected = initial_sample_id
      ),
      selectInput(
        "day0_reference",
        "Set Day 0 Reference",
        choices = c(
          "Date of Diagnosis" = "diagnosis",
          "Date of Transplant (HCT)" = "hct"
        ),
        selected = initial_reference
      ),
      
      sliderInput(
        "time_real", "Available sample timeline",
        min = get_time_window(initial_dta, initial_sample_id)$slider_min,
        max = get_time_window(initial_dta, initial_sample_id)$slider_max,
        value = get_time_window(initial_dta, initial_sample_id)$value,
        round = TRUE,
        step = 1
      ),
      uiOutput("selectedWindowInfo"),
      
      checkboxInput("show_date", "Show Dates", value = FALSE),
      
      tags$details(
        class = "advanced-controls",
        tags$summary(
          div(
            class = "advanced-summary-copy",
            div(class = "advanced-summary-title", "Advanced Display Settings"),
            div(class = "advanced-summary-subtitle", "Plot visibility, sizing, and export tuning")
          ),
          div(class = "advanced-summary-arrow", HTML("&#9662;"))
        ),
        div(
          class = "advanced-controls-body",
          div(
            class = "advanced-plot-actions",
            actionButton("select_all_plots", "Select All", class = "btn-default")
          ),
          checkboxGroupInput(
            "cb_fig1", "Additional panels",
            initial_dta$plot_index %>%
              filter(!key %in% c("Status", "fish_tree"), id == initial_sample_id) %>%
              pull(key),
            initial_dta$plot_index %>%
              filter(!key %in% c("Status", "fish_tree"), id == initial_sample_id) %>%
              pull(key)
          ),
          numericInput("txt_size", "Base font size", min = 1, max = 50, value = 10, step = 1),
          numericInput("fig_width", "Figure width", min = 5, max = 20, value = 12, step = 1),
          numericInput("fig_height", "Add (or subtract) to figure height", min = -20, max = 20, value = 2.5, step = 0.5),
          numericInput("fish_ht", "Fish Plot height", min = 1, max = 10, value = 3, step = 0.5),
          numericInput("leg_buffer", "Legend Buffer (top)", min = -10, max = 10, value = 0, step = 0.1),
          numericInput("cp_width", "Width of Clonal Phylogeny", min = 0.1, max = 1, value = 0.15, step = 0.01),
          numericInput("lab_buffer", "Fish plot label buffer", min = 0, max = 20, value = 9, step = 0.5),
          numericInput("lab_txt_size", "Fish plot label text", min = 1, max = 50, value = 4, step = 0.2),
          numericInput("lab_pt_size", "Fish plot label circle", min = 1, max = 50, value = 13, step = 0.5),
          numericInput("vaf_ht", "VAF height", min = 0.5, max = 50, value = 0.5, step = 0.5)
        )
      ),
      uiOutput("sidebarSummary")
    ),
    mainPanel(
      width = 9,
      uiOutput("dashboardHeader"),
      tabsetPanel(
        id = "main_tabs",
        tabPanel(
          "Clinical Overview",
          div(
            class = "integrated-review-grid",
            div(
              class = "content-card",
              div(
                class = "integrated-panel-head",
                h3("Integrated Patient View", class = "section-title"),
                div(
                  style = "margin-bottom: 14px;",
                  downloadButton(
                    "downloadAppHTML",
                    "Export Dashboard",
                    style = "display: inline-block; width: auto !important; height: auto !important; margin-right: 8px;"
                  ),
                  downloadButton(
                    "downloadHTML",
                    "Export Interactive Plot",
                    style = "display: inline-block; width: auto !important; height: auto !important;"
                  )
                )
              ),
              div(
                class = "plot-panel",
                uiOutput("main_plot_ui")
              )
            ),
            div(
              class = "content-card",
              div(
                class = "integrated-panel-head",
                h3("Variant Review", class = "section-title"),
                downloadButton(
                  "downloadHTMLTable",
                  "Export Variant Table",
                  style = "display: inline-block; width: auto !important; height: auto !important; margin-bottom: 14px;"
                )
              ),
              div(
                class = "table-panel",
                DTOutput("table1")
              )
            )
          )
        ),
        tabPanel(
          "Interpretation Notes",
          div(
            class = "content-card",
            h3("How to Read This Dashboard", class = "section-title"),
            fluidRow(
              column(
                width = 4,
                build_focus_card(
                  "Status and timeline",
                  "Start at the status lane to anchor the patient journey relative to the selected Day 0 reference. This gives the clinical frame before interpreting clonal change."
                )
              ),
              column(
                width = 4,
                build_focus_card(
                  "Clonal evolution",
                  "Use the fish plot and phylogeny to see whether dominant populations expand, contract, or branch over time, especially around relapse or treatment transitions."
                )
              ),
              column(
                width = 4,
                build_focus_card(
                  "Variant drill-down",
                  "Use the Gene Variants table to connect specific genes to clones and inspect whether a mutation persists, emerges, or increases across sampled timepoints."
                )
              )
            )
          )
        ),
        tabPanel(
          "Payload Structure",
          div(
            class = "content-card",
            h3("Payload Structure", class = "section-title"),
            uiOutput("payloadStructureSummary"),
            verbatimTextOutput("payloadStructure")
          )
        )
      )
    )
  )
)

# ------------------------------------------------------------------------------
# Server
# ------------------------------------------------------------------------------

server <- function(input, output, session) {
  plot_selection_state <- reactiveValues(by_run = list())
  payload_state <- reactiveValues(
    payload = initial_dta,
    source_data = NULL,
    file_name = NULL,
    validation = list(
      valid = FALSE,
      type = "empty",
      missing = character(0),
      message = "Upload a CloneTracker paydata.rds to begin."
    )
  )

  observeEvent(input$payload_file, {
    req(input$payload_file)
    
    loaded <- tryCatch(
      readRDS(input$payload_file$datapath),
      error = function(e) {
        payload_state$payload <- initial_dta
        payload_state$source_data <- NULL
        payload_state$file_name <- input$payload_file$name
        payload_state$validation <- list(
          valid = FALSE,
          type = "read-error",
          missing = character(0),
          message = paste("Invalid RDS:", conditionMessage(e))
        )
        NULL
      }
    )
    if (is.null(loaded)) return()
    
    validation <- validate_payload(loaded)
    payload_state$file_name <- input$payload_file$name
    payload_state$validation <- validation
    
    if (isTRUE(validation$valid) && identical(validation$type, "paydata")) {
      payload_state$payload <- loaded
      payload_state$source_data <- NULL
      
      patient_ids <- loaded$time_real$id
      selected_patient <- patient_ids[[1]] %||% initial_sample_id
      updateSelectInput(
        session,
        "ii",
        choices = setNames(patient_ids, patient_ids),
        selected = selected_patient
      )
    } else {
      payload_state$payload <- initial_dta
      payload_state$source_data <- NULL
      updateSelectInput(
        session,
        "ii",
        choices = setNames(initial_dta$time_real$id, initial_dta$time_real$id),
        selected = initial_sample_id
      )
    }
  }, ignoreInit = TRUE)

  active_payload <- reactive({
    payload_state$payload
  })

  active_source_data <- reactive({
    payload_state$source_data
  })
  
  fish_ids <- reactive({
    dta <- active_payload()
    if (isTRUE(dta$metadata$fish_data_available) && !is.atomic(dta$fish_plain)) {
      dta$fish_plain$id
    } else {
      character(0)
    }
  })
  
  sample_id <- reactive({
    req(active_payload())
    selected <- input$ii %||% active_payload()$time_real$id[[1]]
    if (selected %in% active_payload()$time_real$id) {
      selected
    } else {
      active_payload()$time_real$id[[1]]
    }
  })

  reference_dates <- reactive({
    req(sample_id())
    extract_reference_dates(sample_id(), active_source_data(), active_payload())
  })

  selected_reference_key <- reactive({
    requested <- input$day0_reference %||% "hct"
    if (identical(requested, "diagnosis") && is.na(reference_dates()$diagnosis)) {
      return("hct")
    }
    requested
  })

  selected_reference_date <- reactive({
    switch(
      selected_reference_key(),
      diagnosis = reference_dates()$diagnosis,
      hct = reference_dates()$hct,
      reference_dates()$hct
    )
  })

  selected_reference_anchor_day <- reactive({
    hct_date <- reference_dates()$hct
    anchor_date <- selected_reference_date()

    if (is.na(hct_date) || is.na(anchor_date)) {
      return(0)
    }

    as.integer(anchor_date - hct_date)
  })

  selected_reference_label <- reactive({
    switch(
      selected_reference_key(),
      diagnosis = "Date of Diagnosis",
      hct = "Date of Transplant (HCT)",
      "Date of Transplant (HCT)"
    )
  })

  selected_time_window <- reactive({
    req(sample_id())
    default_window <- get_time_window(active_payload(), sample_id())$value
    time_window <- input$time_real
    
    if (is.null(time_window) || length(time_window) != 2) {
      return(c(selected_reference_anchor_day(), default_window[2]))
    }
    
    c(min(time_window), max(time_window))
  })

  selected_window_label <- reactive({
    req(sample_id())
    baseline <- as.Date(active_payload()$time_real %>% filter(id == sample_id()) %>% pull(date_hct))
    time_window <- selected_time_window()

    list(
      start_day = time_window[1],
      end_day = time_window[2],
      start_date = format(baseline + time_window[1], "%b %d, %Y"),
      end_date = format(baseline + time_window[2], "%b %d, %Y"),
      reference_label = selected_reference_label(),
      reference_date = format(selected_reference_date(), "%b %d, %Y"),
      reference_day = selected_reference_anchor_day()
    )
  })
  
  observeEvent(list(input$ii, selected_reference_key()), {
    window <- get_time_window(active_payload(), sample_id())
    anchor_day <- selected_reference_anchor_day()
    current_window <- isolate(input$time_real)
    upper_bound <- if (is.null(current_window) || length(current_window) != 2) {
      window$value[2]
    } else {
      max(current_window[2], anchor_day)
    }

    updateSliderInput(
      session,
      "time_real",
      min = window$slider_min,
      max = window$slider_max,
      value = c(anchor_day, upper_bound)
    )
    
    available_keys <- available_plot_keys()
    stored_keys <- plot_selection_state$by_run[[sample_id()]]
    selected_keys <- stored_keys %||% available_keys
    selected_keys <- intersect(selected_keys, available_keys)
    if (length(selected_keys) == 0 && length(available_keys) > 0) {
      selected_keys <- available_keys
    }

    updateCheckboxGroupInput(
      session, "cb_fig1",
      choices = available_keys,
      selected = selected_keys
    )

    updateSelectInput(session, "day0_reference", selected = selected_reference_key())
    session$sendCustomMessage(
      "highlightTimelineZeroTick",
      list(
        id = "time_real",
        anchor = anchor_day,
        label = paste(selected_reference_label(), "Day 0")
      )
    )
  }, ignoreInit = FALSE)

  observeEvent(input$cb_fig1, {
    req(sample_id())
    plot_selection_state$by_run[[sample_id()]] <- input$cb_fig1 %||% character(0)
  }, ignoreInit = TRUE)

  observeEvent(input$select_all_plots, {
    req(sample_id())
    selected_keys <- available_plot_keys()
    plot_selection_state$by_run[[sample_id()]] <- selected_keys
    updateCheckboxGroupInput(session, "cb_fig1", selected = selected_keys)
  })

  observeEvent(input$time_real, {
    req(sample_id())
    session$sendCustomMessage(
      "highlightTimelineZeroTick",
      list(
        id = "time_real",
        anchor = selected_reference_anchor_day(),
        label = paste(selected_reference_label(), "Day 0")
      )
    )
  })
  
  status_df <- reactive({
    req(sample_id())
    active_payload()$status_plot_data %>%
      filter(id == sample_id()) %>%
      pull(status_data) %>%
      .[[1]]
  })
  
  selected_plot_rows <- reactive({
    req(sample_id())
    active_payload()$plot_index %>% filter(id == sample_id())
  })

  available_plot_keys <- reactive({
    req(sample_id())
    active_payload()$plot_index %>%
      filter(!key %in% c("Status", "fish_tree"), id == sample_id()) %>%
      pull(key)
  })

  filtered_plot_keys <- reactive({
    selected_keys <- input$cb_fig1
    if (is.null(selected_keys)) character(0) else selected_keys
  })
  
  selected_fish_row <- reactive({
    req(sample_id())
    if (!(sample_id() %in% fish_ids())) return(NULL)
    active_payload()$fish_plain %>% filter(id == sample_id())
  })
  
  dt_table <- reactive({
    req(sample_id() %in% fish_ids())
    fish_row <- selected_fish_row()
    mu <- fish_row$mutation_table[[1]] %>% select(-id_mut)
    cpal <- fish_row$fish_palette[[1]]
    
    DT::datatable(
      extensions = "Buttons",
      options = list(
        bPaginate = FALSE,
        autoWidth = TRUE,
        scrollX = TRUE,
        scrollY = "60vh",
        dom = "Bftri",
        buttons = list(
          "copy",
          "print",
          list(
            extend = "collection",
            buttons = c("csv", "excel", "pdf"),
            text = "Download"
          )
        )
      ),
      mu,
      selection = list(
        mode = "single",
        selected = 1,
        target = "row"
      ),
      rownames = FALSE
    ) %>%
      formatStyle(
        " ",
        color = "transparent",
        backgroundColor = styleEqual(
          levels(mu$`Clone ID`),
          cpal[levels(mu$`Clone ID`)]
        )
      )
  })
  
  selected_mutation_id <- reactive({
    req(sample_id() %in% fish_ids())
    mut_tbl <- selected_fish_row()$mutation_table[[1]]
    
    idx <- if (is.null(input$table1_rows_selected)) {
      1
    } else if (input$table1_rows_selected > nrow(mut_tbl)) {
      1
    } else {
      input$table1_rows_selected
    }
    
    mut_tbl$id_mut[[idx]]
  })
  
  summary_values <- reactive({
    req(sample_id())

    dta <- active_payload()
    this_time <- dta$time_real %>% filter(id == sample_id())
    days_followed <- as.character(this_time$day_last[[1]])
    available_timepoints <- get_available_timepoints(dta, sample_id())$points
    sampled_points <- as.character(length(unique(available_timepoints)))
    
    if (sample_id() %in% fish_ids()) {
      fish_row <- selected_fish_row()
      clone_value <- fish_row %>%
        mutate(
          tf = sapply(fish_palette, length),
          tf = glue::glue("{tf} ({donor_clones})")
        ) %>%
        pull(tf) %>%
        as.character()
      
      mx <- fish_row$mutation_table[[1]]
      mutation_value <- as.character(glue::glue("{nrow(mx)} ({length(unique(mx$Gene))})"))
    } else {
      clone_value <- "Clones not available"
      mutation_value <- "Gene variants not available"
    }
    
    list(
      days_followed = days_followed,
      sampled_points = sampled_points,
      clone_value = clone_value,
      mutation_value = mutation_value
    )
  })

  gg_main <- reactive({
    req(sample_id(), status_df())

    dta <- active_payload()
    pal <- dta$palettes
    
    fig_status <- build_status_plot(
      df = status_df(),
      pal = pal,
      dt = input$show_date,
      date_hct = as.Date(dta$time_real %>% filter(id == sample_id()) %>% pull(date_hct)),
      t_rng = selected_time_window(),
      tx_sz = input$txt_size,
      cb = input$cb_fig1
    )
    
    selected_keys <- filtered_plot_keys()
    cli_mrk_plots <- list()
    
    if (length(selected_keys) > 0) {
      for (i in seq_along(selected_keys)) {
        ky <- selected_keys[[i]]
        
        cli_df_row <- dta$clinical_plot_data %>% filter(id == sample_id(), key == ky)
        mrk_df_row <- dta$marker_plot_data %>% filter(id == sample_id(), key == ky)
        
        is_last <- i == length(selected_keys)
        
        if (nrow(cli_df_row) > 0) {
          df_cli <- cli_df_row$data[[1]]
          if (!is.null(df_cli) && nrow(df_cli) > 0) {
            cli_mrk_plots[[length(cli_mrk_plots) + 1]] <- build_clinical_plot(
              df = df_cli,
              pal = pal,
              t_rng = selected_time_window(),
              tx_sz = input$txt_size,
              show_bottom_axis = is_last
            )
          }
        } else if (nrow(mrk_df_row) > 0) {
          df_mrk <- mrk_df_row$data[[1]]
          if (!is.null(df_mrk) && nrow(df_mrk) > 0) {
            yb <- pretty(df_mrk$value, n = 2, min.n = 0)
            yb <- yb[yb >= 0 & yb <= max(df_mrk$value, na.rm = TRUE)]
            
              cli_mrk_plots[[length(cli_mrk_plots) + 1]] <- build_marker_plot(
                df = df_mrk,
                pal = pal,
                yb = yb,
                t_rng = selected_time_window(),
                tx_sz = input$txt_size,
                show_bottom_axis = is_last
              )
          }
        }
      }
    }
    
    fig_st_cli_mrk <- c(list(Status = fig_status), cli_mrk_plots)
    
    yb_tbl <- selected_plot_rows() %>%
      filter(key %in% c("Status", selected_keys)) %>%
      select(key, ybrks)
    
    yb <- yb_tbl$ybrks
    if (length(yb) == 0) yb <- 1
    
    if (length(yb) > 1) {
      min_ht <- if (sum(yb) > 8) 0.5 else 0.7
      rh <- min_ht + 0.25 * (yb - 1)
    } else {
      rh <- 1
    }
    
    if (sample_id() %in% fish_ids()) {
      fish_row <- selected_fish_row()
      
      fig_fish <- build_fish_plot(
        fish_row = fish_row,
        pal = pal,
        t_rng = selected_time_window(),
        tx_sz = input$txt_size,
        lab_buffer = input$lab_buffer,
        lab_txt_size = input$lab_txt_size,
        lab_pt_size = input$lab_pt_size
      )
      
      fig_vaf <- build_vaf_plot(
        fish_row = fish_row,
        idm = selected_mutation_id(),
        pal = pal,
        tx_sz = input$txt_size,
        t_rng = selected_time_window()
      )
      
      fig_tree <- build_tree_plot(
        fish_row = fish_row,
        pal = pal,
        txt_size = input$txt_size
      )
      
      fig1 <- plot_main_fig(
        fig_st_cli_mrk,
        fig_fish,
        fig_vaf,
        fig_tree,
        rh,
        input$cp_width,
        input$fish_ht,
        input$vaf_ht,
        input$leg_buffer
      )
    } else {
      fig1 <- plot_main_fig_clinical(
        fig_st_cli_mrk,
        rh,
        input$cp_width,
        input$fish_ht,
        input$vaf_ht,
        input$leg_buffer
      )
    }
    
    list(
      ggplot = fig1,
      rh = rh,
      has_fish = sample_id() %in% fish_ids()
    )
  })
  
  gp_main <- reactive({
    req(sample_id(), status_df())
    
    plot_height_px <- estimate_plot_height(
      rh = gg_main()$rh,
      has_fish = gg_main()$has_fish,
      fig_height_adjust = input$fig_height
    )
    
    girafe(
      ggobj = gg_main()$ggplot,
      height_svg = max(8, plot_height_px / 96),
      width_svg = input$fig_width
    ) %>%
      girafe_options(
        opts_sizing(rescale = FALSE)
      )
  })
  
  output$main_plot <- renderGirafe({
    req(sample_id(), status_df())
    
    girafe_options(
      gp_main(),
      opts_sizing(rescale = FALSE),
      opts_selection(type = "none"),
      opts_hover(
        girafe_css(
          css = "none",
          area = "opacity:1;",
          text = "fill-opacity:1;font-family:arial;fill:black",
          point = "stroke:black;opacity:0.9;fill:white"
        ),
        reactive = TRUE
      ),
      opts_hover_inv(
        girafe_css(
          css = "none",
          area = "fill:grey;opacity:0.4;stroke:black"
        )
      )
    )
  })
  
  output$main_plot_ui <- renderUI({
    req(sample_id(), status_df())
    
    plot_height_px <- estimate_plot_height(
      rh = gg_main()$rh,
      has_fish = gg_main()$has_fish,
      fig_height_adjust = input$fig_height
    )
    
    girafeOutput("main_plot", width = "100%", height = paste0(plot_height_px, "px"))
  })
  
  output$downloadHTML <- downloadHandler(
    filename = function() {
      paste0("CloneTracker_interactive_plot_", sample_id(), ".html")
    },
    content = function(file) {
      temp_html <- tempfile(fileext = ".html")
      saveWidget(
        widget = gp_main(),
        file = temp_html,
        selfcontained = TRUE
      )
      file.copy(temp_html, file)
    }
  )
  
  output$table1 <- DT::renderDataTable({
    if (sample_id() %in% fish_ids()) {
      dt_table()
    } else {
      DT::datatable(data.frame(Message = "No mutation/fish data available"), options = list(dom = "t"))
    }
  }, server = TRUE)
  
  output$downloadHTMLTable <- downloadHandler(
    filename = function() {
      paste0("CloneTracker_table_", sample_id(), ".html")
    },
    content = function(file) {
      saveWidget(
        widget = dt_table(),
        file = file,
        selfcontained = TRUE
      )
    }
  )
  
  output$downloadAppHTML <- downloadHandler(
    filename = function() {
      paste0("CloneTracker_dashboard_", sample_id(), ".html")
    },
    content = function(file) {
      summary <- summary_values()
      session_text <- paste(capture.output(sessionInfo()), collapse = "\n")
      mutation_widget <- if (sample_id() %in% fish_ids()) {
        dt_table()
      } else {
        DT::datatable(
          data.frame(Message = "No mutation/fish data available"),
          options = list(dom = "t"),
          rownames = FALSE
        )
      }
      
      export_page <- tags$html(
        tags$head(
          tags$meta(charset = "utf-8"),
          tags$title(paste("CloneTracker Dashboard", sample_id())),
          tags$style(HTML("
            body { font-family: Arial, sans-serif; margin: 20px; background: #f5f5f5; color: #222; }
            .summary-grid { display: flex; gap: 16px; margin: 18px 0 24px; }
            .summary-card { flex: 1; background: white; border: 1px solid #ddd; border-radius: 4px; padding: 14px 16px; }
            .summary-title { font-size: 16px; font-weight: 600; color: #555; margin-bottom: 10px; }
            .summary-value { font-size: 30px; font-weight: 700; }
            .panel { background: white; border: 1px solid #ddd; border-radius: 4px; padding: 16px; margin-bottom: 24px; }
            .panel h2 { margin-top: 0; }
          "))
        ),
        tags$body(
          tags$h1(paste("CloneTracker Dashboard:", sample_id())),
          div(
            class = "summary-grid",
            div(
              class = "summary-card",
              div(class = "summary-title", "Days followed post-HCT"),
              div(class = "summary-value", summary$days_followed)
            ),
            div(
              class = "summary-card",
              div(class = "summary-title", "Clones (from donor)"),
              div(class = "summary-value", summary$clone_value)
            ),
            div(
              class = "summary-card",
              div(class = "summary-title", "Variants (Genes)"),
              div(class = "summary-value", summary$mutation_value)
            )
          ),
          div(
            class = "panel",
            tags$h2("Patient ID"),
            gp_main()
          ),
          div(
            class = "panel",
            tags$h2("Gene Variants"),
            mutation_widget
          ),
          div(
            class = "panel",
            tags$h2("Other Details"),
            tags$p("Other details here")
          ),
          div(
            class = "panel",
            tags$h2("Session"),
            tags$pre(session_text)
          )
        )
      )
      
      htmlwidgets::saveWidget(
        widget = htmltools::browsable(export_page),
        file = file,
        selfcontained = TRUE,
        background = "white"
      )
    }
  )

  output$payloadStatus <- renderUI({
    validation <- payload_state$validation
    file_name <- payload_state$file_name %||% "No file uploaded"
    
    if (isTRUE(validation$valid)) {
      div(
        style = "margin-bottom: 12px; color: #0b4f46;",
        strong("Loaded: "),
        file_name,
        br(),
        span("Valid CloneTracker ", validation$type, " payload")
      )
    } else {
      div(
        style = "margin-bottom: 12px; color: #7a3b00;",
        strong(file_name),
        br(),
        validation$message %||% "Payload is not valid.",
        if (length(validation$missing) > 0) {
          tagList(br(), "Missing: ", paste(validation$missing, collapse = ", "))
        }
      )
    }
  })

  output$payloadStructureSummary <- renderUI({
    dta <- active_payload()
    validation <- payload_state$validation
    patients <- dta$time_real$id %||% character(0)
    
    div(
      p(strong("File: "), payload_state$file_name %||% "No file uploaded"),
      p(strong("Validation: "), if (isTRUE(validation$valid)) "valid" else validation$message %||% "not loaded"),
      p(strong("Top-level names: "), paste(names(dta), collapse = ", ")),
      p(strong("Available patients/samples: "), paste(patients, collapse = ", "))
    )
  })

  output$payloadStructure <- renderPrint({
    dta <- active_payload()
    cat("names(payload):\n")
    print(names(dta))
    cat("\nAvailable patients/samples:\n")
    print(dta$time_real$id %||% character(0))
    cat("\nstr(payload):\n")
    str(dta, max.level = 3)
  })

  output$dashboardHeader <- renderUI({
    req(sample_id())
    window <- selected_window_label()
    tagList(
      h2(glue("CloneTracker Clinical Dashboard: Patient {sample_id()}"), class = "dashboard-title"),
      p(
        class = "dashboard-subtitle",
        glue("Viewing timeline window: Day {window$start_day} to Day {window$end_day} ({window$start_date} to {window$end_date})")
      )
    )
  })

  output$sidebarSummary <- renderUI({
    summary <- summary_values()
    div(
      class = "sidebar-summary-panel",
      div(class = "sidebar-summary-title", "Patient Summary"),
      div(
        class = "sidebar-summary-card",
        div(class = "sidebar-summary-label", "Days Followed Post-HCT"),
        div(class = "sidebar-summary-value", summary$days_followed),
        div(class = "sidebar-summary-subtext", paste(summary$sampled_points, "sampled timepoint(s) available in the current patient record."))
      ),
      div(
        class = "sidebar-summary-card",
        div(class = "sidebar-summary-label", "Total Clonal Burden"),
        div(class = "sidebar-summary-value", summary$clone_value),
        div(class = "sidebar-summary-subtext", "Rapid indicator of how many clone populations and donor-linked clones are available for interpretation.")
      ),
      div(
        class = "sidebar-summary-card",
        div(class = "sidebar-summary-label", "Tracked Variants"),
        div(class = "variant-tag", "Variants (Genes)"),
        div(class = "sidebar-summary-value", summary$mutation_value),
        div(class = "sidebar-summary-subtext", "Use the adjacent Variant Review panel to connect genes and mutations to clone behavior across the timeline.")
      )
    )
  })

  output$selectedWindowInfo <- renderUI({
    window <- selected_window_label()
    div(
      class = "slider-selection-note",
      div(class = "slider-note-label", "Selected View Dates"),
      div(
        class = "slider-note-range",
        glue("Day {window$start_day} to Day {window$end_day}")
      ),
      div(
        class = "slider-note-meta",
        div(class = "slider-note-badge", paste(window$start_date, "to", window$end_date)),
        div(class = "slider-note-meta-text", glue("{window$reference_label} anchors Day 0 at original day {window$reference_day}"))
      )
    )
  })
}

shinyApp(ui, server)
