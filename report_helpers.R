# NSWIS Rowing Dashboard Ã¢ÂÂ Helper functions for MSK & Trunk dashboard rendering

library(tidyverse)
# Ensure dplyr functions are not masked by stats, signal, or data.table
filter <- dplyr::filter
lag <- dplyr::lag

# Note: Do not attach jsonlite (library(jsonlite)) as its validate() function masks shiny::validate().
# Use jsonlite::toJSON() directly when serializing JSON payloads.

to_date <- function(d) {
  if (inherits(d, "Date")) return(d)
  if (is.null(d) || length(d) == 0) return(as.Date(character(0)))
  d_char <- as.character(d)
  res <- suppressWarnings(as.Date(d_char, format = "%Y-%m-%d"))
  bad <- is.na(res) & !is.na(d_char) & nzchar(d_char)
  if (any(bad)) res[bad] <- suppressWarnings(as.Date(d_char[bad], format = "%d/%m/%Y"))
  bad <- is.na(res) & !is.na(d_char) & nzchar(d_char)
  if (any(bad)) res[bad] <- suppressWarnings(as.Date(d_char[bad], format = "%m/%d/%Y"))
  res
}

time_to_sec <- function(x) {
  if (is.null(x) || length(x) == 0) return(numeric(0))
  vapply(as.character(x), function(s) {
    if (is.na(s) || !nzchar(s) || s == "No data") return(NA_real_)
    parts <- strsplit(s, ":")[[1]]
    if (length(parts) == 2) {
      m <- suppressWarnings(as.numeric(parts[1]))
      sec <- suppressWarnings(as.numeric(parts[2]))
      if (is.na(m) || is.na(sec)) NA_real_ else m * 60 + sec
    } else if (length(parts) == 3) {
      h <- suppressWarnings(as.numeric(parts[1]))
      m <- suppressWarnings(as.numeric(parts[2]))
      sec <- suppressWarnings(as.numeric(parts[3]))
      if (is.na(h) || is.na(m) || is.na(sec)) NA_real_ else h * 3600 + m * 60 + sec
    } else {
      suppressWarnings(as.numeric(s))
    }
  }, numeric(1), USE.NAMES = FALSE)
}

flag <- function(v, direction, green, amber, green_hi = NA, amber_hi = NA) {
  vapply(seq_along(v), function(i) {
    val <- v[i]; dir <- direction[min(i, length(direction))]
    grn <- green[min(i, length(green))]; amb <- amber[min(i, length(amber))]
    if (is.na(val) || is.na(dir) || is.na(grn)) return("n")
    if (dir == "higher") {
      if (!is.na(grn) && val >= grn) "g"
      else if (!is.na(amb) && val >= amb) "a"
      else "r"
    } else if (dir == "lower") {
      if (!is.na(grn) && val <= grn) "g"
      else if (!is.na(amb) && val <= amb) "a"
      else "r"
    } else if (dir == "binary") {
      if (val > 0) "r" else "g"
    } else "n"
  }, character(1))
}

worst2 <- function(a, b) {
  score <- c(n = 0, g = 1, a = 2, r = 3)
  sa <- score[a]; sb <- score[b]
  sa[is.na(sa)] <- 0; sb[is.na(sb)] <- 0
  c("n", "g", "a", "r")[pmax(sa, sb) + 1]
}

asym_flag <- function(p) {
  case_when(is.na(p) ~ "n", p > 10 ~ "r", p >= 10 ~ "a", TRUE ~ "g")
}

norm_trunk_test <- function(t) {
  t <- as.character(t)
  case_when(
    grepl("prone", t, ignore.case = TRUE) ~ "Prone endurance",
    grepl("supine", t, ignore.case = TRUE) ~ "Supine endurance",
    grepl("left", t, ignore.case = TRUE) & grepl("side", t, ignore.case = TRUE) ~ "Side hold Ã¢ÂÂ left",
    grepl("right", t, ignore.case = TRUE) & grepl("side", t, ignore.case = TRUE) ~ "Side hold Ã¢ÂÂ right",
    TRUE ~ t
  )
}

fmt_dshort <- function(d) {
  if (is.null(d) || length(d) == 0 || is.na(d)) return("Ã¢ÂÂ")
  d <- to_date(d)
  paste(as.integer(format(d, "%d")), format(d, "%b"))
}

fmt_num <- function(x, dp = 0) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return("Ã¢ÂÂ")
  formatC(x, format = "f", digits = dp, big.mark = ",")
}

sgn <- function(x, dp = 0) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return("Ã¢ÂÂ")
  paste0(ifelse(x >= 0, "+", ""), formatC(x, format = "f", digits = dp))
}

esc <- function(x) htmltools::htmlEscape(x %||% "")

`%||%` <- function(a, b) if (is.null(a) || !length(a) || all(is.na(a))) b else a
nz_dp  <- function(x) if (isTRUE(x %% 1 != 0)) 1 else 0

FLAG_LABEL <- c(g = "Green", a = "Amber", r = "Red", n = "Ã¢ÂÂ")
FLAG_COL   <- c(g = "#1E9E5A", a = "#E89B0C", r = "#D6334A", n = "#5B6478")

pill <- function(f, label = FLAG_LABEL[f], cls = "") {
  sprintf('<span class="pill %s %s">%s</span>', f, cls, esc(label))
}

# SVG generator for MSK trend sparkline
svg_msk_trend <- function(d, b) {
  d <- arrange(d, date)
  n <- nrow(d)
  if (n == 0) return("")
  dir <- if (nrow(b) > 0 && !is.na(b$direction[1])) b$direction[1] else "higher"
  grn <- if (nrow(b) > 0 && !is.na(b$green[1])) b$green[1] else 10
  amb <- if (nrow(b) > 0 && !is.na(b$amber[1])) b$amber[1] else 0
  vals <- c(d$worst, grn, amb)
  vals <- vals[!is.na(vals)]
  rng <- diff(range(vals))
  if (rng == 0) rng <- 10
  vmin <- min(vals) - 0.2 * rng
  vmax <- max(vals) + 0.2 * rng
  y_top <- 8.0; y_bot <- 102.0
  y_val <- function(v) pmax(y_top, pmin(y_bot, y_bot - (v - vmin) / (vmax - vmin) * (y_bot - y_top)))
  y_g <- round(y_val(grn), 1)
  y_a <- round(y_val(amb), 1)
  bands <- if (dir == "higher") {
    sprintf('<rect x="34" y="%.1f" width="204" height="%.1f" fill="#E6F5EC"/><rect x="34" y="%.1f" width="204" height="%.1f" fill="#FDF0D2"/><rect x="34" y="%.1f" width="204" height="%.1f" fill="#FBE1E5"/>',
            y_top, max(0.1, y_g - y_top), y_g, max(0.1, y_a - y_g), y_a, max(0.1, y_bot - y_a))
  } else {
    sprintf('<rect x="34" y="%.1f" width="204" height="%.1f" fill="#FBE1E5"/><rect x="34" y="%.1f" width="204" height="%.1f" fill="#FDF0D2"/><rect x="34" y="%.1f" width="204" height="%.1f" fill="#E6F5EC"/>',
            y_top, max(0.1, y_a - y_top), y_a, max(0.1, y_g - y_a), y_g, max(0.1, y_bot - y_g))
  }
  std_line <- sprintf('<line x1="34" x2="238" y1="%.1f" y2="%.1f" stroke="#1E9E5A" stroke-width="1.2" stroke-dasharray="4 3"/><text x="30" y="%.1f" text-anchor="end" font-size="9" fill="#5B6478">%s</text>',
                      y_g, y_g, y_g + 3, round(grn))
  xs <- if (n == 1) 136 else round(34 + (seq_len(n) - 1) / (n - 1) * 204, 1)
  ys <- round(y_val(d$worst), 1)
  pts_str <- paste(sprintf("%.1f,%.1f", xs, ys), collapse = " ")
  poly_tag <- sprintf('<polyline points="%s" fill="none" stroke="#0024D3" stroke-width="2" stroke-linejoin="round"/>', pts_str)
  dots <- vapply(seq_len(n), function(i) {
    dot_col <- FLAG_COL[[d$f[i] %||% "n"]] %||% "#0024D3"
    sprintf('<circle cx="%.1f" cy="%.1f" r="3.6" fill="%s" stroke="#fff" stroke-width="1.4"/>', xs[i], ys[i], dot_col)
  }, character(1))
  dates <- vapply(seq_len(n), function(i) {
    sprintf('<text x="%.1f" y="116" text-anchor="middle" font-size="9" fill="#5B6478">%s</text>', xs[i], fmt_dshort(d$date[i]))
  }, character(1))
  latest_val <- d$worst[n]
  unit_str <- if (nzchar(d$unit[n] %||% "")) paste0(" ", d$unit[n]) else ""
  latest_txt <- sprintf('<text x="%.1f" y="%.1f" text-anchor="end" font-size="10" font-weight="700" fill="#141B2D">%s%s</text>',
                        xs[n] - 6, ys[n] - 7, latest_val, unit_str)
  sprintf('<svg viewBox="0 0 260 124" role="img" aria-label="%s trend">%s%s%s%s%s%s</svg>',
          esc(d$test[1]), bands, std_line, poly_tag, paste(dots, collapse = ""), paste(dates, collapse = ""), latest_txt)
}

# SVG generator for Trunk area chart
svg_trunk <- function(d, b) {
  d <- arrange(d, date)
  d <- d[!is.na(d$value), ]
  n <- nrow(d)
  if (n == 0) return("")
  b_green <- if (nrow(b) > 0 && !is.na(b$green[1])) b$green[1] else 150
  b_amber <- if (nrow(b) > 0 && !is.na(b$amber[1])) b$amber[1] else 90
  max_v <- max(c(d$value, b_green), na.rm = TRUE)
  ymax <- if (max_v > 150) 200 else 150
  y0 <- 108.0
  y_top <- if (ymax == 200) 14.5 else 21.0
  scale_y <- (y0 - y_top) / ymax
  y_val <- function(v) pmax(y_top, pmin(y0, y0 - v * scale_y))
  y_steps <- if (ymax == 200) seq(0, 200, by = 50) else seq(0, 150, by = 50)
  grid_lines <- vapply(y_steps, function(s) {
    yp <- round(y_val(s), 1)
    sprintf('<line x1="34" x2="278" y1="%.1f" y2="%.1f" stroke="rgba(20,27,45,.08)"/><text x="29" y="%.1f" text-anchor="end" font-size="9" fill="#5B6478">%ds</text>', yp, yp, yp + 3, s)
  }, character(1))
  y_grn <- round(y_val(b_green), 1); y_amb <- round(y_val(b_amber), 1)
  thresh_lines <- sprintf('<line x1="34" x2="278" y1="%.1f" y2="%.1f" stroke="#1E9E5A" stroke-width="1.3" stroke-dasharray="4 3"/><line x1="34" x2="278" y1="%.1f" y2="%.1f" stroke="#D6334A" stroke-width="1.3" stroke-dasharray="4 3"/>', y_grn, y_grn, y_amb, y_amb)
  xs <- if (n == 1) 156 else round(34 + (seq_len(n) - 1) / (n - 1) * 244, 1)
  ys <- round(y_val(d$value), 1)
  pts_str <- paste(sprintf("%.1f,%.1f", xs, ys), collapse = " ")
  poly_tag <- sprintf('<polyline points="%s" fill="none" stroke="#0024D3" stroke-width="2" stroke-linejoin="round"/>', pts_str)
  poly_area <- sprintf('<polygon points="%.1f,%.1f %s %.1f,%.1f" fill="rgba(255,255,255,.6)"/>',
                       xs[1], y0, pts_str, xs[n], y0)
  dots <- vapply(seq_len(n), function(i) {
    c_fill <- FLAG_COL[[d$f[i] %||% "n"]] %||% "#0024D3"
    sprintf('<circle cx="%.1f" cy="%.1f" r="3.6" fill="%s" stroke="#fff" stroke-width="1.4"/>', xs[i], ys[i], c_fill)
  }, character(1))
  dates <- vapply(seq_len(n), function(i) {
    sprintf('<text x="%.1f" y="124" text-anchor="middle" font-size="9" fill="#5B6478">%s</text>', xs[i], fmt_dshort(d$date[i]))
  }, character(1))
  sprintf('<svg viewBox="0 0 300 132" role="img" aria-label="%s">%s%s%s%s%s%s</svg>',
          esc(d$test[1]), paste(grid_lines, collapse = ""), thresh_lines, poly_area, poly_tag, paste(dots, collapse = ""), paste(dates, collapse = ""))
}

render_msk_dashboard_html <- function(ath_name, msk_data, benchmarks_data, comments_data = NULL) {
  if (is.null(msk_data) || nrow(msk_data) == 0) {
    return('<div class="report-dashboard-container"><div class="callout callout-info" style="margin:20px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No MSK Screening Records</h4><p style="color:#5B6478;margin-bottom:0;">No musculoskeletal screening entries were found.</p></div></div>')
  }
  
  ath_col <- if ("name" %in% names(msk_data)) "name" else if ("athlete" %in% names(msk_data)) "athlete" else NULL
  msk_df <- if (!is.null(ath_col)) msk_data %>% dplyr::filter(.data[[ath_col]] == ath_name) else tibble()
  if (nrow(msk_df) == 0) {
    return(sprintf('<div class="report-dashboard-container"><div class="callout callout-info" style="margin:20px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No MSK Screening Records</h4><p style="color:#5B6478;margin-bottom:0;">No musculoskeletal screening entries were found for <b>%s</b>.</p></div></div>', esc(ath_name)))
  }
  
  mb <- if (!is.null(benchmarks_data) && nrow(benchmarks_data) > 0 && "domain" %in% names(benchmarks_data)) {
    benchmarks_data %>% dplyr::filter(domain == "MSK")
  } else {
    tibble(test = character(), direction = character(), green = numeric(), amber = numeric(),
           green_hi = numeric(), amber_hi = numeric(), label = character())
  }
  
  canonical_regions <- c(
    "Thoracic Spine",
    "Lumbopelvic",
    "Hip",
    "Posterior Chain / Neural",
    "Ankle"
  )
  region_subs <- c(
    "Thoracic Spine"           = "Trunk rotation and reach",
    "Lumbopelvic"              = "Pelvic rotation into the catch",
    "Hip"                      = "Catch compression and finish extension",
    "Posterior Chain / Neural" = "Hamstring and neural length at the reach",
    "Ankle"                    = "Shin angle at full compression"
  )
  test_display_map <- c(
    "Thoracic Rotation" = "Thoracic rotation",
    "Thoracic rotation" = "Thoracic rotation",
    "Long Sit Rockover" = "Long sit rockover",
    "Long sit rockover" = "Long sit rockover",
    "Sit & Reach" = "Sit and reach",
    "Sit and reach" = "Sit and reach",
    "Hip Flexion" = "Hip flexion",
    "Hip flexion" = "Hip flexion",
    "Hip Internal Rotation" = "Hip IR",
    "Hip IR" = "Hip IR",
    "Thomas Hip Extension" = "Thomas test Ã¢ÂÂ hip extension",
    "Thomas test Ã¢ÂÂ hip extension" = "Thomas test Ã¢ÂÂ hip extension",
    "Active Knee Extension" = "Active knee extension (AKE)",
    "Active knee extension (AKE)" = "Active knee extension (AKE)",
    "Active Knee Extension Left" = "Active knee extension (AKE)",
    "Active Knee Extension Right" = "Active knee extension (AKE)",
    "MHFAKE" = "Maximum hip flexion active knee extension (MHFAKE)",
    "Maximum hip flexion active knee extension (MHFAKE)" = "Maximum hip flexion active knee extension (MHFAKE)",
    "Active Slump" = "Active slump",
    "Active slump" = "Active slump",
    "Ankle Dorsiflexion" = "Ankle dorsiflexion (knee-to-wall)",
    "Ankle dorsiflexion (knee-to-wall)" = "Ankle dorsiflexion (knee-to-wall)"
  )

  msk_all <- msk_df %>%
    mutate(
      date = to_date(date),
      region = case_when(
        grepl("Thoracic", test, ignore.case = TRUE) ~ "Thoracic Spine",
        grepl("Rockover|Sit.*Reach", test, ignore.case = TRUE) ~ "Lumbopelvic",
        grepl("Hip Flexion|Internal Rotation|Hip IR|Thomas", test, ignore.case = TRUE) ~ "Hip",
        grepl("Slump|Knee Extension|AKE|MHFAKE", test, ignore.case = TRUE) ~ "Posterior Chain / Neural",
        grepl("Ankle|Dorsiflexion", test, ignore.case = TRUE) ~ "Ankle",
        region %in% c("Thoracic / Rib", "Thoracic Spine") ~ "Thoracic Spine",
        region %in% c("Lumbar / Pelvis", "Lumbopelvic") ~ "Lumbopelvic",
        region %in% c("Hip") ~ "Hip",
        region %in% c("Posterior Chain / Neural") ~ "Posterior Chain / Neural",
        region %in% c("Knee / Ankle", "Ankle") ~ "Ankle",
        TRUE ~ region
      ),
      unit = case_when(
        grepl("Ankle|Dorsiflexion|Sit.*Reach", test, ignore.case = TRUE) ~ "cm",
        TRUE ~ "ÃÂ°"
      )
    ) %>%
    left_join(select(mb, test, direction, green, amber, green_hi, amber_hi, label), by = "test") %>%
    mutate(
      bilateral = !is.na(right),
      worst  = case_when(!bilateral ~ left, direction == "lower" ~ pmax(left, right), TRUE ~ pmin(left, right)),
      asym   = ifelse(bilateral & direction != "binary", abs(left - right) / pmax(left, right) * 100, NA_real_),
      f      = worst2(flag(worst, direction, green, amber, green_hi, amber_hi), asym_flag(asym)),
      short  = sub(" Ã¢ÂÂ .*$", "", test),
      display_test = coalesce(test_display_map[test], test)
    )
  
  msk_a <- msk_all %>% dplyr::filter(date == max(date, na.rm = TRUE))
  msk_n <- table(factor(msk_a$f, levels = c("g", "a", "r")))
  
  cutoff_date <- max(msk_all$date, na.rm = TRUE) - 365
  recent_reds <- msk_all %>%
    dplyr::filter(date >= cutoff_date, f == "r") %>%
    pull(test) %>% unique()
  if (length(recent_reds) == 0) {
    recent_reds <- msk_all %>% dplyr::filter(f == "r") %>% pull(test) %>% unique()
  }
  red_tests_to_plot <- head(recent_reds, 3)

  rows <- character()
  all_regs <- c(canonical_regions, setdiff(unique(msk_a$region), canonical_regions))
  for (reg in all_regs) {
    d <- dplyr::filter(msk_a, region == reg)
    if (nrow(d) == 0) next
    sub_title <- region_subs[[reg]] %||% ""
    rows <- c(rows, sprintf('<tr class="region"><td colspan="4"><span>%s</span><em>%s</em></td></tr>',
                            esc(reg), esc(sub_title)))
    for (i in seq_len(nrow(d))) {
      x <- d[i, ]
      bin <- x$direction %in% "binary"
      row_cls <- paste0("row-", x$f)
      disp_name <- x$display_test %||% x$test
      test_label <- paste0(esc(disp_name), if (nzchar(x$unit %||% "")) sprintf(' <small>(%s)</small>', esc(x$unit)) else "")
      std_label <- esc(x$label %||% "")
      
      if (bin) {
        l_str <- if (x$left > 0) "Pos" else "Neg"
        r_str <- if (is.na(x$right)) "Ã¢ÂÂ" else if (x$right > 0) "Pos" else "Neg"
        rows <- c(rows, sprintf('<tr class="%s"><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>',
                                row_cls, test_label, l_str, r_str, std_label))
      } else if (is.na(x$right)) {
        l_str <- paste0(fmt_num(x$left, nz_dp(x$left)), if (nzchar(x$unit %||% "") && x$unit == "ÃÂ°") "ÃÂ°" else if (nzchar(x$unit %||% "") && x$unit == "cm") " cm" else "")
        rows <- c(rows, sprintf('<tr class="%s"><td>%s</td><td colspan="2">%s</td><td>%s</td></tr>',
                                row_cls, test_label, l_str, std_label))
      } else {
        l_str <- paste0(fmt_num(x$left, nz_dp(x$left)), if (nzchar(x$unit %||% "") && x$unit == "ÃÂ°") "ÃÂ°" else if (nzchar(x$unit %||% "") && x$unit == "cm") " cm" else "")
        r_str <- paste0(fmt_num(x$right, nz_dp(x$right)), if (nzchar(x$unit %||% "") && x$unit == "ÃÂ°") "ÃÂ°" else if (nzchar(x$unit %||% "") && x$unit == "cm") " cm" else "")
        rows <- c(rows, sprintf('<tr class="%s"><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>',
                                row_cls, test_label, l_str, r_str, std_label))
      }
    }
  }

  trend_cards <- character()
  if (length(red_tests_to_plot) > 0) {
    for (t in red_tests_to_plot) {
      dt <- msk_all %>% dplyr::filter(test == t) %>% arrange(date)
      bt <- mb %>% dplyr::filter(test == t)
      last_pt <- tail(dt, 1)
      first_pt <- dt[1, ]
      ch <- last_pt$worst - first_pt$worst
      dir_hi <- (bt$direction[1] %||% "higher") == "higher"
      is_better <- if (!is.na(ch)) (if (dir_hi) ch > 0 else ch < 0) else FALSE
      status_word <- if (last_pt$f == "g") "Now at standard" else if (isTRUE(is_better)) "Improving" else "Below standard"
      
      unit_s <- if (nzchar(last_pt$unit %||% "")) paste0(" ", last_pt$unit) else ""
      meta_str <- if (!is.na(ch)) {
        sprintf('%s ÃÂ· %s%s since %s', status_word, sgn(ch, nz_dp(ch)), unit_s, fmt_dshort(first_pt$date))
      } else {
        sprintf('%s ÃÂ· Latest %s', status_word, fmt_dshort(last_pt$date))
      }
      
      svg_code <- svg_msk_trend(dt, bt)
      disp_t <- last_pt$display_test %||% last_pt$test
      trend_cards <- c(trend_cards, sprintf(
        '<div class="trend"><h3>%s <small>(%s)</small></h3><div class="tmeta"><i class="%s"></i>%s</div>%s</div>',
        esc(disp_t), esc(last_pt$unit %||% ""), last_pt$f, meta_str, svg_code
      ))
    }
  }
  
  c_txt <- ""
  if (!is.null(comments_data) && nrow(comments_data) > 0) {
    ath_id <- msk_df$athlete_id[1]
    cr <- comments_data %>% dplyr::filter(athlete_id == ath_id, section == "msk")
    if (nrow(cr) > 0 && !is.na(cr$comment[1])) c_txt <- cr$comment[1]
  }
  if (!nzchar(c_txt)) {
    c_txt <- sprintf("Screening completed on %s: %d test(s) at standard, %d in monitor zone, %d red flag(s).",
                     fmt_dshort(max(msk_a$date, na.rm = TRUE)), msk_n[["g"]], msk_n[["a"]], msk_n[["r"]])
  }
  
  trend_html <- if (length(trend_cards) > 0) {
    paste0('<div class="trends">', paste(trend_cards, collapse = ""), '</div>',
           '<div class="tnote">Shown for tests flagged red at any screen in the last 12 months (up to 3). Shaded bands: green = meets standard, amber = within 10%, red = more than 10% below.</div>')
  } else {
    '<div class="tnote" style="padding:10px 14px;background:#EAF6EF;border-radius:6px;color:#1E9E5A;font-weight:600;margin-bottom:10px">No musculoskeletal tests were flagged red at any screen in the last 12 months. All movements are currently on track or in the monitor zone.</div>'
  }
  
  paste0(
    '<div class="report-dashboard-container">',
    '<h2 class="sec">Screening Results</h2>',
    '<table class="msk"><thead><tr><th>Test</th><th>Left</th><th>Right</th><th>Standard</th></tr></thead><tbody>',
    paste(rows, collapse = ""),
    '</tbody></table>',
    '<div class="legend">',
    '<span><i style="background:var(--green)"></i>Meets standard</span>',
    '<span><i style="background:var(--amber)"></i>Within 10% of standard</span>',
    '<span><i style="background:var(--red)"></i>More than 10% from standard</span>',
    '</div>',
    '<h2 class="sec">Progress on Previous Red Flags</h2>',
    trend_html,
    '</div>'
  )
}

render_trunk_dashboard_html <- function(ath_name, trunk_data, benchmarks_data, comments_data = NULL) {
  if (is.null(trunk_data) || nrow(trunk_data) == 0) {
    return('<div class="report-dashboard-container"><div class="callout callout-info" style="margin:20px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No Trunk Capacity Records</h4><p style="color:#5B6478;margin-bottom:0;">No trunk endurance test records were found.</p></div></div>')
  }
  
  ath_col <- if ("name" %in% names(trunk_data)) "name" else if ("athlete" %in% names(trunk_data)) "athlete" else NULL
  tr_df <- if (!is.null(ath_col)) trunk_data %>% dplyr::filter(.data[[ath_col]] == ath_name) else tibble()
  if (nrow(tr_df) == 0) {
    return(sprintf('<div class="report-dashboard-container"><div class="callout callout-info" style="margin:20px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No Trunk Capacity Records</h4><p style="color:#5B6478;margin-bottom:0;">No trunk endurance test records were found for <b>%s</b>.</p></div></div>', esc(ath_name)))
  }
  
  tb <- if (!is.null(benchmarks_data) && nrow(benchmarks_data) > 0 && "domain" %in% names(benchmarks_data)) {
    benchmarks_data %>% dplyr::filter(domain == "Trunk") %>% mutate(norm_test = norm_trunk_test(test))
  } else if (!is.null(benchmarks_data) && nrow(benchmarks_data) > 0 && "Test" %in% names(benchmarks_data)) {
    benchmarks_data %>% mutate(norm_test = norm_trunk_test(Test), green = Green, amber = Amber, direction = Direction)
  } else {
    tibble(norm_test = character(), direction = character(), green = numeric(), amber = numeric())
  }
  
  tr_a <- tr_df %>%
    mutate(norm_test = norm_trunk_test(test),
           date = to_date(date)) %>%
    left_join(select(tb, norm_test, direction, green, amber), by = "norm_test") %>%
    mutate(f = flag(value, direction, green, amber),
           test = factor(norm_test, levels = c("Prone endurance", "Supine endurance", "Side hold Ã¢ÂÂ left", "Side hold Ã¢ÂÂ right")))
  
  trunk_card_html <- function(t) {
    d <- dplyr::filter(tr_a, test == t) %>% arrange(date)
    b <- dplyr::filter(tb, norm_test == t)
    if (nrow(d) == 0) return("")
    
    d_num <- dplyr::filter(d, !is.na(value))
    if (nrow(d_num) > 0) {
      last <- tail(d_num, 1)
      first <- d_num[1, ]
      ch <- last$value - first$value
      to_green <- if (last$f != "g" && nrow(b) > 0 && !is.na(b$green[1])) {
        sprintf(" ÃÂ· <b>%s s</b> to green", max(0, b$green[1] - last$value))
      } else ""
      
      paste0('<div class="tcard z-', last$f, '"><h3>', esc(t), pill(last$f), '</h3>',
             sprintf('<div class="meta">Latest <b>%s s</b> ÃÂ· %s s since first test%s</div>',
                     last$value, sgn(ch), to_green),
             svg_trunk(d_num, b), '</div>')
    } else {
      paste0('<div class="tcard z-n"><h3>', esc(t), pill("n"), '</h3>',
             '<div class="meta">No recorded test scores</div>',
             svg_trunk(d, b), '</div>')
    }
  }

  tw <- tr_a %>% select(date, test, value) %>%
    pivot_wider(names_from = test, values_from = value) %>%
    arrange(date)
  
  trunk_cols <- levels(tr_a$test)
  trows <- vapply(seq_len(nrow(tw)), function(i) {
    vals <- vapply(trunk_cols, function(col_nm) {
      if (col_nm %in% names(tw)) fmt_num(tw[[col_nm]][i]) else "Ã¢ÂÂ"
    }, character(1))
    paste0("<tr><td>", fmt_dshort(tw$date[i]), "</td>", paste0("<td>", vals, "</td>", collapse = ""), "</tr>")
  }, character(1))

  c_txt <- ""
  if (!is.null(comments_data) && nrow(comments_data) > 0) {
    ath_id <- tr_df$athlete_id[1]
    cr <- comments_data %>% dplyr::filter(athlete_id == ath_id, section == "trunk")
    if (nrow(cr) > 0 && !is.na(cr$comment[1])) c_txt <- cr$comment[1]
  }
  if (!nzchar(c_txt)) {
    tr_latest <- tr_a %>% dplyr::filter(!is.na(value)) %>% group_by(test) %>% slice_max(date, n = 1, with_ties = FALSE) %>% ungroup()
    grn_cnt <- sum(tr_latest$f == "g")
    c_txt <- sprintf("Trunk endurance testing history across %d recorded session(s). Latest status: %d test(s) at benchmark standard (Ã¢ÂÂ¥ 150 s).",
                     nrow(tw), grn_cnt)
  }

  paste0(
    '<div class="report-dashboard-container">',
    '<h2 class="sec">Trunk Capacity Ã¢ÂÂ Time Series</h2>',
    '<div class="tgrid">', paste(vapply(levels(tr_a$test), trunk_card_html, character(1)), collapse = ""), '</div>',
    '<div class="legend">',
    '<span><i style="background:var(--green)"></i>Green Ã¢ÂÂ¥ 150 s</span>',
    '<span><i style="background:var(--amber)"></i>Amber 90Ã¢ÂÂ149 s</span>',
    '<span><i style="background:var(--red)"></i>Red &lt; 90 s</span>',
    '<span>Card colour = latest result ÃÂ· dashed lines = zone thresholds</span>',
    '</div>',
    '<h2 class="sec">Session Data (seconds)</h2>',
    '<table class="st"><thead><tr><th>Session</th><th>Prone endurance</th><th>Supine endurance</th><th>Side hold Ã¢ÂÂ left</th><th>Side hold Ã¢ÂÂ right</th></tr></thead><tbody>',
    paste(trows, collapse = ""),
    '</tbody></table>',
    '</div>'
  )
}

render_physiology_dashboard_html <- function(ath_name, phys_data, benchmarks_data, comments_data = NULL, athletes_data = NULL, part = c("all", "cards", "table")) {
  part <- match.arg(part)
  if (is.null(phys_data) || nrow(phys_data) == 0) {
    if (part == "cards") return("")
    return('<div class="callout callout-info" style="margin:10px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No Physiology Records</h4><p style="color:#5B6478;margin-bottom:0;">No physiology testing records were found.</p></div>')
  }

  ath_col <- if (!is.null(athletes_data)) {
    if ("name" %in% names(athletes_data)) "name" else if ("athlete" %in% names(athletes_data)) "athlete" else NULL
  } else NULL
  ath_row <- if (!is.null(ath_col)) athletes_data %>% dplyr::filter(.data[[ath_col]] == ath_name) else tibble()
  ath_id <- if (nrow(ath_row) > 0 && "athlete_id" %in% names(ath_row)) ath_row$athlete_id[1] else NA
  ath_sex <- if (nrow(ath_row) > 0 && "sex" %in% names(ath_row) && !is.na(ath_row$sex[1])) {
    s <- toupper(substr(as.character(ath_row$sex[1]), 1, 1))
    if (s %in% c("M", "F")) s else "M"
  } else "M"
  bw <- if (nrow(ath_row) > 0 && "body_mass_kg" %in% names(ath_row) && !is.na(ath_row$body_mass_kg[1])) as.numeric(ath_row$body_mass_kg[1]) else NA_real_

  ph_df <- tibble()
  if (!is.na(ath_id) && "athlete_id" %in% names(phys_data)) {
    ph_df <- dplyr::filter(phys_data, athlete_id == ath_id)
  }
  if (nrow(ph_df) == 0) {
    p_col <- if ("name" %in% names(phys_data)) "name" else if ("athlete" %in% names(phys_data)) "athlete" else NULL
    if (!is.null(p_col)) {
      ph_df <- dplyr::filter(phys_data, .data[[p_col]] == ath_name)
    }
  }
  if (nrow(ph_df) == 0) {
    if (part == "cards") return("")
    return(sprintf('<div class="callout callout-info" style="margin:10px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No Physiology Records</h4><p style="color:#5B6478;margin-bottom:0;">No physiology test records were found for <b>%s</b>.</p></div>', esc(ath_name)))
  }

  pb <- if (!is.null(benchmarks_data) && nrow(benchmarks_data) > 0 && "domain" %in% names(benchmarks_data)) {
    benchmarks_data %>%
      dplyr::filter(domain == "Physiology", sex %in% c("All", ath_sex)) %>%
      arrange(test, sex == "All") %>%
      distinct(test, .keep_all = TRUE)
  } else {
    tibble(test = character(), target = numeric(), direction = character(),
           green = numeric(), amber = numeric(), green_hi = numeric(), amber_hi = numeric())
  }

  watts_fn <- function(t, d) 2.8 / (t / d)^3
  ph_derived <- list()
  p2k <- ph_df %>% dplyr::filter(test == "2000 m erg")
  if (nrow(p2k) > 0) ph_derived[[length(ph_derived) + 1]] <- p2k %>% mutate(test = "2000 m avg power", unit = "W", value = round(watts_fn(value, 2000)))
  pvo2 <- ph_df %>% dplyr::filter(test == "VO2max")
  if (nrow(pvo2) > 0 && !is.na(bw) && bw > 0) ph_derived[[length(ph_derived) + 1]] <- pvo2 %>% mutate(test = "VO2max (relative)", unit = "mL/kg/min", value = round(value * 1000 / bw, 1))

  ph_all <- bind_rows(c(list(ph_df), ph_derived))
  ph_order <- c("2000 m erg", "2000 m avg power", "5000 m erg", "30R20 distance",
                "VO2max", "VO2max (relative)", "LT1 power", "LT2 power",
                "Peak power (7 strokes)", "Heart rate max")
  ph_levels <- union(ph_order, unique(ph_all$test))

  PH_LABEL <- c(
    "2000 m erg" = "2000 m ergometer",
    "2000 m avg power" = "2000 m avg power",
    "5000 m erg" = "5000 m ergometer",
    "30R20 distance" = "30 min rate 20 distance",
    "VO2max" = "VO₂max",
    "VO2max (relative)" = "VO₂max (relative)",
    "LT1 power" = "LT1 power (2 mmol)",
    "LT2 power" = "LT2 power (4 mmol)",
    "Peak power (7 strokes)" = "Peak power (7 strokes)",
    "Heart rate max" = "Heart rate max"
  )

  ph_tbl <- ph_all %>%
    mutate(test = factor(test, levels = ph_levels)) %>%
    arrange(test, date) %>%
    group_by(test, unit) %>%
    summarise(previous = if (n() > 1) nth(value, -2) else NA_real_, current = last(value), .groups = "drop") %>%
    mutate(test = as.character(test)) %>%
    left_join(select(pb, test, target, direction, green, amber, green_hi, amber_hi), by = "test") %>%
    mutate(pct = ifelse(direction == "lower", target / current * 100, current / target * 100),
           f   = flag(current, direction, green, amber, green_hi, amber_hi),
           label = ifelse(test %in% names(PH_LABEL), PH_LABEL[test], test))

  phc <- function(t, which = "current") {
    r <- ph_tbl[ph_tbl$test == t, , drop = FALSE]
    if (nrow(r) > 0 && which %in% names(r) && length(r[[which]]) > 0) r[[which]][1] else NA_real_
  }
  phf <- function(t) {
    r <- ph_tbl[ph_tbl$test == t, , drop = FALSE]
    if (nrow(r) > 0 && !is.na(r$f[1])) r$f[1] else "n"
  }
  fmt_time <- function(s) ifelse(is.na(s), "–", { s <- round(s, 1); sprintf("%d:%04.1f", as.integer(s %/% 60), s %% 60) })

  t2k <- phc("2000 m erg")
  t5k <- phc("5000 m erg")
  d30 <- phc("30R20 distance")
  lt1 <- phc("LT1 power")
  lt1_sub <- if (!is.na(bw) && bw > 0 && !is.na(lt1)) sprintf("%.2f W/kg", lt1 / bw) else "2 mmol"
  lt2 <- phc("LT2 power")
  lt2_sub <- if (!is.na(bw) && bw > 0 && !is.na(lt2)) sprintf("%.2f W/kg", lt2 / bw) else "4 mmol"

  kpi_tile <- function(label, val, unit, sub, f_cls) {
    u_html <- if (nzchar(unit)) sprintf("<small>%s</small>", esc(unit)) else ""
    sprintf('<div class="kpi %s"><span>%s</span><b>%s%s</b><em>%s</em></div>',
            f_cls, esc(label), val, u_html, esc(sub))
  }

  kp <- paste0(
    kpi_tile("2000 m erg", fmt_time(t2k), "", if (!is.na(t2k) && !is.na(phc("2000 m erg", "previous"))) sprintf("%s s vs previous", sgn(t2k - phc("2000 m erg", "previous"), 1)) else "–", phf("2000 m erg")),
    kpi_tile("5000 m erg", fmt_time(t5k), "", if (!is.na(t5k) && !is.na(phc("5000 m erg", "previous"))) sprintf("%s s vs previous", sgn(t5k - phc("5000 m erg", "previous"), 1)) else "–", phf("5000 m erg")),
    kpi_tile("30R20", fmt_num(d30), "m", if (is.na(d30) || d30 <= 0) "–" else sprintf("%s /500m avg", fmt_time(1800 / (d30 / 500))), phf("30R20 distance")),
    kpi_tile("LT1 power", fmt_num(lt1), "W", lt1_sub, phf("LT1 power")),
    kpi_tile("LT2 power", fmt_num(lt2), "W", lt2_sub, phf("LT2 power"))
  )

  ph_fmt <- function(val, u = "") {
    if (is.null(val) || length(val) == 0 || is.na(val)) return("–")
    if (identical(u, "s")) fmt_time(val)
    else if (u %in% c("mL/kg/min", "L/min")) fmt_num(val, 1)
    else fmt_num(val)
  }

  prows <- vapply(seq_len(nrow(ph_tbl)), function(i) {
    x <- ph_tbl[i, ]
    tr_label <- paste0(esc(x$label), if (x$unit != "s" && nzchar(x$unit)) paste0(" (", esc(x$unit), ")") else "")
    tr_prev <- ph_fmt(x$previous, x$unit)
    tr_curr <- paste0("<b>", ph_fmt(x$current, x$unit), "</b>")
    tr_tgt <- if (is.na(x$target)) "–" else ph_fmt(x$target, x$unit)
    tr_pct <- if (is.na(x$pct)) "–" else sprintf("%.1f%%", x$pct)
    tr_flag <- if (x$f == "n") "–" else pill(x$f)
    sprintf("<tr><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>",
            tr_label, tr_prev, tr_curr, tr_tgt, tr_pct, tr_flag)
  }, character(1))

  c_txt <- ""
  if (!is.null(comments_data) && nrow(comments_data) > 0 && !is.na(ath_id)) {
    cr <- comments_data %>% dplyr::filter(athlete_id == ath_id, section == "physiology")
    if (nrow(cr) > 0 && !is.na(cr$comment[1])) c_txt <- cr$comment[1]
  }
  if (!nzchar(c_txt)) {
    c_txt <- sprintf("Physiology testing history across recorded sessions. Latest 2000m erg: %s (Benchmark: %s).",
                     fmt_time(phc("2000 m erg")), if (is.na(phc("2000 m erg", "target"))) "–" else fmt_time(phc("2000 m erg", "target")))
  }

  table_markup <- paste0(
    '<table class="rc" style="margin-bottom:0;"><thead><tr><th>Measure</th><th>Previous</th><th>Current</th><th>Benchmark</th><th>% Bench</th><th>Flag</th></tr></thead><tbody>',
    paste(prows, collapse = ""),
    '</tbody></table>'
  )

  if (part == "cards") {
    return(paste0('<div class="kpis k5" style="margin: 12px 0 16px 0;">', kp, '</div>'))
  }
  if (part == "table") {
    return(table_markup)
  }

  paste0(
    '<div class="report-dashboard-container" style="margin-top: 15px;">',
    '<h2 class="sec">Physiology Snapshot</h2>',
    '<div class="kpis k5">', kp, '</div>',
    '<h2 class="sec">Testing Results</h2>',
    table_markup,
    '</div>'
  )
}


# ==============================================================================
# S&C Dashboard Helpers Ã¢ÂÂ Strength & Countermovement Jump (sample_sc_card format)
# ==============================================================================

render_strength_dashboard_html <- function(ath_name, sc_data = NULL, bm_lookup = NULL, club_df = NULL) {
  if (is.null(club_df) || nrow(club_df) == 0) {
    if (file.exists("data/athletes.csv")) {
      club_df <- readr::read_csv("data/athletes.csv", show_col_types = FALSE) %>%
        mutate(sex = ifelse(toupper(substr(as.character(sex), 1, 1)) == "M", "Male", "Female"))
    }
  }
  if (is.null(bm_lookup) || nrow(bm_lookup) == 0) {
    if (file.exists("data/Dashboard_benchmarks.csv")) {
      bm_lookup <- read.csv("data/Dashboard_benchmarks.csv", stringsAsFactors = FALSE)
    }
  }
  
  ath_row <- if (!is.null(club_df) && nrow(club_df) > 0) club_df %>% dplyr::filter(name == ath_name) else data.frame()
  if (nrow(ath_row) == 0) {
    return(sprintf('<div class="sc-card"><div class="callout callout-info" style="margin:20px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No Athlete Selected</h4></div></div>'))
  }
  ath_sex <- ath_row$sex[1]
  
  # Support wide format input (e.g. df_strength with exercise columns)
  if (!is.null(sc_data) && nrow(sc_data) > 0) {
    if (!"test" %in% names(sc_data)) {
      cols_to_pivot <- intersect(names(sc_data), c("Squat", "Back squat", "Back Squat", "Squat (kg)",
                                                   "Deadlift", "Deadlift (kg)", "Trap bar deadlift",
                                                   "Clean", "Power clean", "Power Clean", "Clean (kg)",
                                                   "Bench Pull", "Bench pull", "Bench Pull (kg)", "Prone Row",
                                                   "Bench Press", "Bench press", "Bench Press (kg)",
                                                   "Pull/ Chin Ups", "Chin-up", "Chin-ups", "Chin up", "Pull Ups",
                                                   "Pull/ Chin Ups (reps)", "Chin-up (reps)"))
      if (length(cols_to_pivot) > 0) {
        sc_data <- sc_data %>%
          tidyr::pivot_longer(cols = all_of(cols_to_pivot), names_to = "test", values_to = "value") %>%
          mutate(
            unit = ifelse(grepl("chin|pull", test, ignore.case = TRUE), "reps", "kg"),
            test = gsub("\\s*\\((kg|reps)\\)", "", test, ignore.case = TRUE)
          )
      }
    }
    if ("date" %in% names(sc_data)) {
      sc_data$date <- to_date(sc_data$date)
    }
    if ("value" %in% names(sc_data)) {
      sc_data$value <- suppressWarnings(as.numeric(sc_data$value))
    }
  }
  
  ex_map <- list(
    list(key="squat", names=c("Squat", "Back squat", "Back Squat", "Squat (kg)"), label="Back squat", default_unit="kg"),
    list(key="deadlift", names=c("Deadlift", "Deadlift (kg)", "Trap bar deadlift"), label="Deadlift", default_unit="kg"),
    list(key="clean", names=c("Clean", "Power clean", "Power Clean", "Clean (kg)"), label="Power clean", default_unit="kg"),
    list(key="bench_pull", names=c("Bench Pull", "Bench pull", "Bench Pull (kg)", "Prone Row"), label="Bench pull", default_unit="kg"),
    list(key="bench_press", names=c("Bench Press", "Bench press", "Bench Press (kg)"), label="Bench press", default_unit="kg"),
    list(key="chin", names=c("Pull/ Chin Ups", "Chin-up", "Chin-ups", "Chin up", "Pull Ups", "Pull/ Chin Ups (reps)", "Chin-up (reps)"), label="Chin-up", default_unit="reps")
  )
  
  squad_sc <- if (!is.null(sc_data) && nrow(sc_data) > 0 && !is.null(club_df) && nrow(club_df) > 0) {
    sc_data %>%
      inner_join(select(club_df, name, sex), by="name") %>%
      dplyr::filter(sex == ath_sex, !is.na(value))
  } else data.frame()
    
  strength_rows <- list()
  has_any_data <- FALSE
  
  for (ex in ex_map) {
    ath_tests <- if (!is.null(sc_data) && nrow(sc_data) > 0) {
      sc_data %>%
        dplyr::filter(name == ath_name, test %in% ex$names, !is.na(value)) %>%
        arrange(desc(date))
    } else data.frame()
      
    unit_val <- ex$default_unit
    ath_val <- NULL
    if (nrow(ath_tests) > 0) {
      latest <- ath_tests[1, ]
      val_num <- suppressWarnings(as.numeric(latest$value))
      if (!is.na(val_num)) {
        has_any_data <- TRUE
        if (!is.na(latest$unit) && nzchar(as.character(latest$unit))) {
          unit_val <- as.character(latest$unit)
        }
        ath_val <- list(
          v = val_num,
          date = as.character(latest$date),
          age_days = as.numeric(Sys.Date() - as.Date(latest$date))
        )
      }
    }
    
    sq_summary <- list(n = 0)
    if (nrow(squad_sc) > 0) {
      sq_latest_per_ath <- squad_sc %>%
        dplyr::filter(test %in% ex$names, !is.na(value)) %>%
        group_by(name) %>%
        arrange(desc(date)) %>%
        slice(1) %>%
        ungroup()
        
      sq_vals <- na.omit(sq_latest_per_ath$value)
      sq_summary$n <- length(sq_vals)
      if (length(sq_vals) >= 3) {
        qs <- quantile(sq_vals, probs = c(0.25, 0.5, 0.75), na.rm=TRUE)
        sq_summary$q1 <- round(unname(qs[1]), 1)
        sq_summary$med <- round(unname(qs[2]), 1)
        sq_summary$q3 <- round(unname(qs[3]), 1)
      } else if (length(sq_vals) > 0) {
        sq_summary$med <- round(median(sq_vals), 1)
      }
    }
    
    ra_bench <- list()
    if (!is.null(bm_lookup) && nrow(bm_lookup) > 0) {
      bm <- bm_lookup %>% dplyr::filter(sex == ath_sex, Test %in% ex$names)
      if (nrow(bm) > 0) {
        o_low <- if (!is.na(bm$OrangeLow[1])) as.numeric(bm$OrangeLow[1]) else NULL
        o_high <- if (!is.na(bm$OrangeHigh[1])) as.numeric(bm$OrangeHigh[1]) else NULL
        if (!is.null(o_low)) ra_bench[[length(ra_bench)+1]] <- list(col="U23", v=o_low)
        if (!is.null(o_high)) ra_bench[[length(ra_bench)+1]] <- list(col="Senior", v=o_high)
      }
    }
    
    strength_rows[[length(strength_rows)+1]] <- list(
      key = ex$key,
      label = ex$label,
      unit = unit_val,
      value = ath_val,
      squad = sq_summary,
      ra = ra_bench
    )
  }
  
  if (!has_any_data && all(sapply(strength_rows, function(x) x$squad$n == 0))) {
    return(sprintf('<div class="sc-card"><div class="callout callout-info" style="margin:20px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No Strength Testing Records</h4><p style="color:#5B6478;margin-bottom:0;">No strength testing entries were found for <b>%s</b>.</p></div></div>', esc(ath_name)))
  }
  
  payload <- list(
    athlete = ath_name,
    sex = ath_sex,
    strength = strength_rows
  )
  json_data <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")
  sex_label <- if (ath_sex == "Male") "men" else "women"
  
  tpl <- '
<div class="sc-card" id="sc-strength-root">
<style>
.sc-card {
  --bg: #eef2f7; --card: #ffffff; --ink: #14213d; --muted: #5b6b86; --line: #d9e0ea; --navy: #0b1f45; --gold: #f2c200;
  --accent: #1f6feb; --accent-soft: rgba(31,111,235,.13); --accent2: #0f9d8a; --warn: #b26b00; --grid: #e6ebf2;
  --squad: rgba(91,107,134,.28); --squadline: #8a97ad;
  --s1: #a9d4ff; --s2: #5aa6ef; --s3: #2b6cb8; --s4: #8a94a6; --s5: #0b2a55; --chip: #f2f5fa; --tip: #0b1f45; --tipink: #fff;
  font-family: "Public Sans", system-ui, -apple-system, "Segoe UI", sans-serif;
  color: var(--ink);
  padding: 0 4px 20px;
}
.sc-card section.card {
  background: var(--card); border: 1px solid var(--line); border-radius: 14px; padding: 18px 22px 20px; margin-bottom: 16px;
  box-shadow: 0 2px 6px rgba(0,0,0,0.03);
}
.sc-card section.card h2 {
  margin: 0 0 6px; font-size: 17px; font-weight: 800; color: var(--navy); display: flex; align-items: center; gap: 8px;
}
.sc-card .legend { display: flex; gap: 16px; flex-wrap: wrap; font-size: 12px; color: var(--muted); margin: 6px 0 14px; }
.sc-card .legend i { display: inline-block; width: 10px; height: 10px; border-radius: 3px; margin-right: 6px; vertical-align: -1px; }
.sc-card svg text { fill: var(--muted); font-size: 11px; }
.sc-card svg .ink { fill: var(--ink); }
#sc-str-tip { position: fixed; pointer-events: none; background: var(--tip); color: var(--tipink); font-size: 12px; padding: 7px 11px; border-radius: 8px; box-shadow: 0 6px 22px rgba(0,0,0,.25); opacity: 0; transition: opacity .12s; max-width: 320px; z-index: 9999; }
</style>

<section class="card">
  <h2>Strength</h2>
  <div class="legend" id="sc-str-legend">
    <span><i style="background:var(--accent);border-radius:50%"></i>this athlete (tested 1RM)</span>
    <span><i style="background:var(--squad)"></i>NSWIS squad __SEX_LABEL__, middle 50%</span>
    <span><i style="background:var(--squadline);transform:rotate(45deg);width:8px;height:8px"></i>squad median</span>
    <span>squad = NSWIS squad; current tests only</span>
  </div>
  <svg id="sc-str-svg" style="width:100%;height:auto;display:block;"></svg>
</section>
<div id="sc-str-tip"></div>

<script>
(function() {
  const D = __DATA_JSON__;
  const NS = "http://www.w3.org/2000/svg";
  const el = (tag, attrs = {}, parent) => {
    const e = document.createElementNS(NS, tag);
    for (const [k, v] of Object.entries(attrs)) e.setAttribute(k, v);
    if (parent) parent.append(e);
    return e;
  };
  const fmt = (v, d = 0) => v == null || !isFinite(v) ? "Ã¢ÂÂ" : (+v).toFixed(d);
  const fmtD = (s) => s ? new Date(s + "T00:00:00").toLocaleDateString("en-AU", { day: "numeric", month: "short", year: "numeric" }) : "Ã¢ÂÂ";
  
  const tip = document.getElementById("sc-str-tip");
  const showTip = (ev, html) => {
    if (!tip) return;
    tip.innerHTML = html;
    tip.style.opacity = 1;
    const x = Math.min(ev.clientX + 14, window.innerWidth - 320);
    tip.style.left = x + "px";
    tip.style.top = (ev.clientY + 14) + "px";
  };
  const hideTip = () => { if (tip) tip.style.opacity = 0; };
  const bindTip = (node, html) => {
    node.addEventListener("mousemove", (e) => showTip(e, typeof html === "function" ? html() : html));
    node.addEventListener("mouseleave", hideTip);
  };
  
  function drawStrength() {
    const svg = document.getElementById("sc-str-svg");
    if (!svg) return;
    svg.innerHTML = "";
    const W = 900;
    const L = 165, R = 145, rowH = 48;
    const rows = D.strength.filter(s => (s.value && s.value.v != null) || (s.ra && s.ra.length > 0) || (s.squad && s.squad.n > 0));
    const totalH = Math.max(120, rows.length * rowH + 24);
    svg.setAttribute("viewBox", `0 0 ${W} ${totalH}`);
    svg.setAttribute("width", "100%");
    svg.setAttribute("height", "auto");
    
    rows.forEach((s, i) => {
      const y = 24 + i * rowH;
      const ra = s.ra || [];
      const sq = s.squad || {};
      const hasVal = s.value && s.value.v != null && isFinite(s.value.v);
      const athV = hasVal ? +s.value.v : null;
      
      const vals = []
        .concat(ra.map(r => r.v))
        .concat(hasVal ? [athV] : [])
        .concat(sq.med != null ? [sq.q1, sq.q3] : [])
        .filter(n => n != null && isFinite(n));
      if (!vals.length) return;
      
      const lo = Math.min(...vals) * 0.85;
      const hi = Math.max(...vals) * 1.10;
      const span = Math.max(1, hi - lo);
      const x = (v) => L + (W - L - R) * (v - lo) / span;
      
      // Left labels
      el("text", { x: L - 14, y: y + 4, "text-anchor": "end", class: "ink", style: "font-weight:700;font-size:12.5px" }, svg).textContent = s.label;
      if (hasVal) {
        el("text", { x: L - 14, y: y + 17, "text-anchor": "end", style: "font-size:10.5px" }, svg).textContent = "tested " + fmtD(s.value.date);
      } else {
        el("text", { x: L - 14, y: y + 17, "text-anchor": "end", style: "font-size:10.5px;fill:var(--muted)" }, svg).textContent = "not tested";
      }
      
      // Track
      el("rect", { x: L, y: y - 4, width: Math.max(0, W - L - R), height: 8, rx: 4, fill: "var(--grid)" }, svg);
      
      // Squad IQR band
      if (sq.med != null && sq.q1 != null && sq.q3 != null && isFinite(sq.q1) && isFinite(sq.q3)) {
        const band = el("rect", {
          x: x(sq.q1),
          y: y - 7,
          width: Math.max(4, x(sq.q3) - x(sq.q1)),
          height: 14,
          rx: 4,
          fill: "var(--squad)"
        }, svg);
        el("path", { d: `M${x(sq.med)},${y - 7} l5,7 l-5,7 l-5,-7 z`, fill: "var(--squadline)" }, svg);
        bindTip(band, `<b>NSWIS squad ${D.sex === "Male" ? "men" : "women"} Ã¢ÂÂ ${s.label}</b><br>median ${fmt(sq.med, 0)} ${s.unit} ÃÂ· middle 50% ${fmt(sq.q1, 0)}Ã¢ÂÂ${fmt(sq.q3, 0)} ${s.unit}<br>current tested 1RMs, n ${sq.n}`);
      }
      
      // Benchmark lines
      ra.forEach(r => {
        if (r.v == null || !isFinite(r.v)) return;
        el("line", { x1: x(r.v), x2: x(r.v), y1: y - 10, y2: y + 10, stroke: "var(--muted)", "stroke-width": 1.5 }, svg);
        const t = el("text", { x: x(r.v), y: y + 23, "text-anchor": "middle", style: "font-weight:700;font-size:10px" }, svg);
        t.textContent = `${r.col} ${r.v} ${s.unit}`;
      });
      
      // Right value & Athlete tested marker
      if (hasVal) {
        const mk = el("circle", { cx: x(athV), cy: y, r: 7, fill: "var(--accent)", stroke: "var(--card)", "stroke-width": 2 }, svg);
        el("text", { x: W - R + 14, y: y + 2, class: "ink", style: "font-weight:800;font-size:13.5px" }, svg).textContent = `${fmt(athV, 0)} ${s.unit}`;
        el("text", { x: W - R + 14, y: y + 17, style: "font-size:11px;fill:var(--muted)" }, svg).textContent = sq.med != null ? `squad ${fmt(sq.med, 0)} ${s.unit} (n ${sq.n})` : `squad: n ${sq.n || 0}`;
        bindTip(mk, `<b>${s.label}</b> Ã¢ÂÂ ${fmt(athV, 0)} ${s.unit} (tested 1RM)<br>${fmtD(s.value.date)}<br>Squad median: ${sq.med != null ? fmt(sq.med, 0) + " " + s.unit : "Ã¢ÂÂ"}`);
      } else {
        el("text", { x: W - R + 14, y: y + 2, style: "font-size:12px;fill:var(--muted);font-weight:600" }, svg).textContent = "not tested";
        if (sq.n) {
          el("text", { x: W - R + 14, y: y + 17, style: "font-size:10.5px;fill:var(--muted)" }, svg).textContent = sq.med != null ? `squad ${fmt(sq.med, 0)} ${s.unit} (n ${sq.n})` : `squad: n ${sq.n}`;
        }
      }
    });
  }
  
  drawStrength();
  window.addEventListener("resize", () => {
    clearTimeout(window.__sc_str_r);
    window.__sc_str_r = setTimeout(drawStrength, 100);
  });
})();
</script>
</div>
'
  
  html <- sub("__SEX_LABEL__", sex_label, tpl, fixed = TRUE)
  html <- sub("__DATA_JSON__", json_data, html, fixed = TRUE)
  html
}


render_jumps_dashboard_html <- function(ath_name, fdecks_data = NULL, bm_lookup = NULL, club_df = NULL) {
  if (is.null(club_df) || nrow(club_df) == 0) {
    if (file.exists("data/athletes.csv")) {
      club_df <- readr::read_csv("data/athletes.csv", show_col_types = FALSE) %>%
        mutate(sex = ifelse(toupper(substr(as.character(sex), 1, 1)) == "M", "Male", "Female"))
    }
  }
  if (is.null(bm_lookup) || nrow(bm_lookup) == 0) {
    if (file.exists("data/Dashboard_benchmarks.csv")) {
      bm_lookup <- read.csv("data/Dashboard_benchmarks.csv", stringsAsFactors = FALSE)
    }
  }
  
  ath_row <- if (!is.null(club_df) && nrow(club_df) > 0) club_df %>% dplyr::filter(name == ath_name) else data.frame()
  if (nrow(ath_row) == 0) {
    return(sprintf('<div class="sc-card"><div class="callout callout-info" style="margin:20px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No Athlete Selected</h4></div></div>'))
  }
  ath_sex <- ath_row$sex[1]
  
  if (!is.null(fdecks_data) && nrow(fdecks_data) > 0) {
    if ("date" %in% names(fdecks_data)) {
      fdecks_data$date <- to_date(fdecks_data$date)
    }
    if ("value" %in% names(fdecks_data)) {
      fdecks_data$value <- suppressWarnings(as.numeric(fdecks_data$value))
    }
  }
  
  j_map <- list(
    list(key="pti", names=c("CMJ Concentric Impulse", "Concentric Impulse", "Positive take-off impulse"), label="Concentric impulse", unit="NÃÂ·s"),
    list(key="jh", names=c("CMJ Max Jump Height (Imp-Mom)", "Max Jump Height (Imp-Mom)", "Jump height (Imp-Mom)", "CMJ Jump Height"), label="Jump height (Imp-Mom)", unit="cm"),
    list(key="cmf", names=c("CMJ Concentric Mean Force", "Concentric Mean Force"), label="Concentric mean force", unit="N"),
    list(key="pp", names=c("CMJ Peak Power", "Peak Power"), label="Peak power", unit="W")
  )
  
  squad_sc <- if (!is.null(fdecks_data) && nrow(fdecks_data) > 0 && !is.null(club_df) && nrow(club_df) > 0) {
    fdecks_data %>%
      inner_join(select(club_df, name, sex), by="name") %>%
      dplyr::filter(sex == ath_sex, !is.na(value))
  } else data.frame()
    
  jumps_list <- list()
  has_any_data <- FALSE
  
  for (jm in j_map) {
    ath_s <- if (!is.null(fdecks_data) && nrow(fdecks_data) > 0) {
      fdecks_data %>%
        dplyr::filter(name == ath_name, test %in% jm$names, !is.na(value)) %>%
        group_by(date) %>%
        summarise(v = round(mean(value, na.rm=TRUE), 2), n = n(), .groups="drop") %>%
        arrange(date) %>%
        mutate(date = as.character(date))
    } else data.frame()
      
    if (nrow(ath_s) == 0) next
    has_any_data <- TRUE
    
    v_all <- ath_s$v
    base_val <- if (length(v_all) >= 5) median(head(v_all, -3)) else median(v_all)
    latest_val <- tail(v_all, 1)
    
    sd_val <- if (length(v_all) >= 3) sd(v_all) else base_val * 0.05
    swc_val <- round(max(sd_val * 0.2, base_val * 0.015), 2)
    roll_bar <- round(swc_val * 2.5, 2)
    
    # Squad monthly distribution
    squad_m <- list()
    if (nrow(squad_sc) > 0) {
      squad_m_df <- squad_sc %>%
        dplyr::filter(test %in% jm$names) %>%
        mutate(m = substr(as.character(date), 1, 7)) %>%
        group_by(m) %>%
        summarise(
          n = n_distinct(name),
          q1 = round(quantile(value, 0.25, na.rm=TRUE), 1),
          med = round(median(value, na.rm=TRUE), 1),
          q3 = round(quantile(value, 0.75, na.rm=TRUE), 1),
          .groups = "drop"
        ) %>%
        arrange(m)
      squad_m <- squad_m_df
    }
      
    sq_now <- list(n = 0, med = NULL)
    pctile <- NULL
    if (nrow(squad_sc) > 0) {
      sq_latest_all <- squad_sc %>%
        dplyr::filter(test %in% jm$names) %>%
        group_by(name) %>%
        arrange(desc(date)) %>%
        slice(1) %>%
        ungroup()
        
      sq_now_vals <- na.omit(sq_latest_all$value)
      sq_now <- list(
        n = length(sq_now_vals),
        med = if (length(sq_now_vals) > 0) round(median(sq_now_vals), 1) else NULL
      )
      
      if (length(sq_now_vals) >= 3) {
        pctile <- round(mean(sq_now_vals <= latest_val) * 100)
      }
    }
    
    series_arr <- lapply(seq_len(nrow(ath_s)), function(i) {
      list(ath_s$date[i], ath_s$v[i], ath_s$n[i])
    })
    
    jumps_list[[length(jumps_list)+1]] <- list(
      key = jm$key,
      label = jm$label,
      unit = jm$unit,
      latest = latest_val,
      base = round(base_val, 2),
      swc = swc_val,
      roll_bar = roll_bar,
      series = series_arr,
      squad = squad_m,
      squad_now = sq_now,
      percentile = pctile
    )
  }
  
  if (!has_any_data || length(jumps_list) == 0) {
    return(sprintf('<div class="sc-card"><div class="callout callout-info" style="margin:20px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No Jump Testing Records</h4><p style="color:#5B6478;margin-bottom:0;">No Countermovement Jump (CMJ) entries were found for <b>%s</b>.</p></div></div>', esc(ath_name)))
  }
  
  payload <- list(
    athlete = ath_name,
    sex = ath_sex,
    jumps = jumps_list
  )
  json_data <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")
  sex_label <- if (ath_sex == "Male") "men" else "women"
  
  tpl <- '
<div class="sc-card" id="sc-jumps-root">
<style>
.sc-card {
  --bg: #eef2f7; --card: #ffffff; --ink: #14213d; --muted: #5b6b86; --line: #d9e0ea; --navy: #0b1f45; --gold: #f2c200;
  --accent: #1f6feb; --accent-soft: rgba(31,111,235,.13); --accent2: #0f9d8a; --warn: #b26b00; --grid: #e6ebf2;
  --squad: rgba(91,107,134,.28); --squadline: #8a97ad;
  --s1: #a9d4ff; --s2: #5aa6ef; --s3: #2b6cb8; --s4: #8a94a6; --s5: #0b2a55; --chip: #f2f5fa; --tip: #0b1f45; --tipink: #fff;
  font-family: "Public Sans", system-ui, -apple-system, "Segoe UI", sans-serif;
  color: var(--ink);
  padding: 0 4px 20px;
}
.sc-card section.card {
  background: var(--card); border: 1px solid var(--line); border-radius: 14px; padding: 18px 22px 20px; margin-bottom: 16px;
  box-shadow: 0 2px 6px rgba(0,0,0,0.03);
}
.sc-card section.card h2 {
  margin: 0 0 6px; font-size: 17px; font-weight: 800; color: var(--navy); display: flex; align-items: center; gap: 8px;
}
.sc-card p.note {
  font-size: 12px; color: var(--muted); margin: 0 0 10px;
}
.sc-card .chips {
  display: flex; gap: 8px; margin: 8px 0 12px; flex-wrap: wrap;
}
.sc-card .chip {
  padding: 6px 14px; font-size: 12px; font-weight: 600; border-radius: 20px;
  border: 1px solid var(--line); background: var(--card); color: var(--muted);
  cursor: pointer; transition: all .15s ease;
}
.sc-card .chip:hover {
  border-color: var(--accent); color: var(--navy);
}
.sc-card .chip[aria-pressed="true"] {
  background: var(--navy); color: #fff; border-color: var(--navy); box-shadow: 0 2px 5px rgba(11,31,69,.2);
}
.sc-card .legend {
  display: flex; gap: 14px; flex-wrap: wrap; font-size: 11.5px; color: var(--muted); margin: 6px 0 10px;
}
.sc-card .legend i {
  display: inline-block; width: 10px; height: 10px; border-radius: 3px; margin-right: 5px; vertical-align: -1px;
}
.sc-card .jstats {
  display: flex; gap: 24px; flex-wrap: wrap; align-items: baseline; margin: 10px 0 14px; padding: 10px 14px;
  border: 1px solid var(--line); border-radius: 10px; background: var(--chip);
}
.sc-card .jstats .k {
  font-size: 10px; letter-spacing: .6px; text-transform: uppercase; color: var(--muted); font-weight: 600; display: block; margin-bottom: 2px;
}
.sc-card .jstats .v {
  font-size: 16px; font-weight: 800; color: var(--navy);
}
.sc-card .jstats .s {
  font-size: 11px; color: var(--muted); margin-left: 2px;
}
.sc-card svg text {
  fill: var(--muted); font-size: 11px;
}
.sc-card svg .ink {
  fill: var(--ink);
}
.sc-card .hit {
  cursor: crosshair;
}
#sc-jumps-tip {
  position: fixed; pointer-events: none; background: var(--tip); color: var(--tipink); font-size: 12px;
  padding: 7px 11px; border-radius: 8px; box-shadow: 0 6px 22px rgba(0,0,0,.25); opacity: 0;
  transition: opacity .12s; max-width: 320px; z-index: 9999;
}
</style>

<section class="card">
  <h2>Countermovement jump</h2>
  <p class="note" id="sc-j-note">7-session rolling mean ÃÂ· Countermovement Jump (CMJ)</p>
  <div class="chips noprint" id="sc-j-chips"></div>
  <div class="legend">
    <span><i style="background:var(--accent)"></i>this athlete, 7-session rolling mean</span>
    <span><i style="background:var(--squad)"></i>NSWIS squad __SEX_LABEL__, middle 50%</span>
    <span><i style="background:none;border-top:2px dotted var(--squadline);border-radius:0;height:0"></i>squad median</span>
    <span><i style="background:var(--accent-soft)"></i>trivial zone (&plusmn; smallest worthwhile change)</span>
    <span><i style="background:none;border:1px dashed var(--muted)"></i>change bar (real beyond this)</span>
  </div>
  <div class="jstats" id="sc-j-stats"></div>
  <svg id="sc-j-trend" style="width:100%;height:auto;display:block;"></svg>
</section>
<div id="sc-jumps-tip"></div>

<script>
(function() {
  const D = __DATA_JSON__;
  const NS = "http://www.w3.org/2000/svg";
  const el = (tag, attrs = {}, parent) => {
    const e = document.createElementNS(NS, tag);
    for (const [k, v] of Object.entries(attrs)) e.setAttribute(k, v);
    if (parent) parent.append(e);
    return e;
  };
  const fmt = (v, d = 1) => v == null || !isFinite(v) ? "Ã¢ÂÂ" : (+v).toFixed(d);
  const fmtD = (s) => s ? new Date(s + "T00:00:00").toLocaleDateString("en-AU", { day: "numeric", month: "short", year: "numeric" }) : "Ã¢ÂÂ";
  const ord = (n) => n + (["th","st","nd","rd"][((n % 100) - 20) % 10] || ["th","st","nd","rd"][n % 100] || "th");
  
  const tip = document.getElementById("sc-jumps-tip");
  const showTip = (ev, html) => {
    if (!tip) return;
    tip.innerHTML = html;
    tip.style.opacity = 1;
    const x = Math.min(ev.clientX + 14, window.innerWidth - 320);
    tip.style.left = x + "px";
    tip.style.top = (ev.clientY + 14) + "px";
  };
  const hideTip = () => { if (tip) tip.style.opacity = 0; };
  
  const J = Object.fromEntries(D.jumps.map(j => [j.key, j]));
  let cur = D.jumps[0] ? D.jumps[0].key : null;
  
  const chipsEl = document.getElementById("sc-j-chips");
  if (chipsEl && D.jumps.length > 0) {
    chipsEl.innerHTML = D.jumps.map(j => `<button class="chip" data-k="${j.key}" aria-pressed="${j.key === cur}">${j.label}</button>`).join("");
    chipsEl.addEventListener("click", (e) => {
      const b = e.target.closest(".chip");
      if (!b) return;
      cur = b.dataset.k;
      [...chipsEl.children].forEach(c => c.setAttribute("aria-pressed", c.dataset.k === cur));
      drawTrend();
    });
  }
  
  function drawTrend() {
    const j = J[cur];
    const svg = document.getElementById("sc-j-trend");
    if (!svg || !j) return;
    svg.innerHTML = "";
    
    const W = 860;
    const h = 230, L = 50, R = 20, T = 14, B = 28;
    svg.setAttribute("viewBox", `0 0 ${W} ${h}`);
    svg.setAttribute("width", "100%");
    svg.setAttribute("height", "auto");
    
    const s = (j.series || []).map(([d, v, n]) => ({ t: new Date(d + "T00:00:00").getTime(), d, v, n }));
    if (!s.length) {
      el("text", { x: L, y: 40 }, svg).textContent = "no jump test data recorded";
      return;
    }
    
    // Rolling mean (up to 7 sessions)
    const roll = s.map((p, i) => {
      const win = s.slice(Math.max(0, i - 6), i + 1);
      return win.length >= Math.min(3, s.length) ? win.reduce((a, b) => a + b.v, 0) / win.length : null;
    });
    const rs = s.map((p, i) => ({ ...p, r: roll[i] })).filter(p => p.r != null);
    if (!rs.length) {
      el("text", { x: L, y: 40 }, svg).textContent = "too few sessions for trend line";
      return;
    }
    
    const sqm = (j.squad || []).map(m => ({ ...m, t: new Date(m.m + "-15T00:00:00").getTime() })).filter(m => m.t >= rs[0].t - 30 * 864e5);
    const vs = rs.map(p => p.r)
      .concat(j.base != null && j.roll_bar != null ? [j.base - j.roll_bar, j.base + j.roll_bar] : [])
      .concat(sqm.flatMap(m => [m.q1, m.q3]))
      .filter(v => v != null && isFinite(v));
      
    const lo = Math.min(...vs);
    const hi = Math.max(...vs);
    const pad = (hi - lo) * 0.1 || 1;
    const t0 = rs[0].t;
    const t1 = rs[rs.length - 1].t || t0 + 1;
    
    const X = (t) => L + (W - L - R) * (t - t0) / Math.max(1, t1 - t0);
    const Y = (v) => T + (h - T - B) * (1 - (v - lo + pad) / Math.max(1, hi - lo + 2 * pad));
    
    // Y Gridlines
    for (let k = 0; k <= 4; k++) {
      const v = lo - pad + (hi - lo + 2 * pad) * k / 4;
      el("line", { x1: L, x2: W - R, y1: Y(v), y2: Y(v), stroke: "var(--grid)" }, svg);
      el("text", { x: L - 6, y: Y(v) + 4, "text-anchor": "end" }, svg).textContent = fmt(v, j.unit === "cm" ? 1 : 0);
    }
    
    // X Axis Months
    const months = [];
    const d0 = new Date(t0); d0.setDate(1);
    const diffMonths = Math.max(1, (t1 - t0) / (30.44 * 864e5));
    const stepMonths = diffMonths > 12 ? 3 : diffMonths > 6 ? 2 : 1;
    for (let d = new Date(d0); d.getTime() <= t1; d.setMonth(d.getMonth() + stepMonths)) {
      if (d.getTime() >= t0) months.push(new Date(d));
    }
    months.forEach(d => {
      el("text", { x: X(d.getTime()), y: h - 8, "text-anchor": "middle" }, svg).textContent = d.toLocaleDateString("en-AU", { month: "short", year: "2-digit" });
    });
    
    // Baseline and trivial zone
    if (j.base != null) {
      if (j.swc) {
        el("rect", {
          x: L,
          width: Math.max(0, W - L - R),
          y: Y(j.base + j.swc),
          height: Math.max(1, Y(j.base - j.swc) - Y(j.base + j.swc)),
          fill: "var(--accent-soft)"
        }, svg);
      }
      el("line", { x1: L, x2: W - R, y1: Y(j.base), y2: Y(j.base), stroke: "var(--muted)", "stroke-width": 1 }, svg);
      el("text", { x: L + 6, y: Y(j.base) - 5, style: "font-weight:600" }, svg).textContent = `baseline ${fmt(j.base, 1)} ${j.unit}`;
      if (j.roll_bar) {
        for (const sg of [1, -1]) {
          el("line", { x1: L, x2: W - R, y1: Y(j.base + sg * j.roll_bar), y2: Y(j.base + sg * j.roll_bar), stroke: "var(--muted)", "stroke-dasharray": "4 4" }, svg);
        }
      }
    }
    
    // Squad IQR band and median dashed line
    if (sqm.length > 1) {
      const cx = (tt) => Math.max(L, Math.min(W - R, X(tt)));
      const bandD = sqm.map((m, i) => `${i ? "L" : "M"}${cx(m.t)},${Y(m.q3)}`).join("") +
                    [...sqm].reverse().map(m => `L${cx(m.t)},${Y(m.q1)}`).join("") + "Z";
      el("path", { d: bandD, fill: "var(--squad)" }, svg);
      const medD = sqm.map((m, i) => `${i ? "L" : "M"}${cx(m.t)},${Y(m.med)}`).join("");
      el("path", { d: medD, fill: "none", stroke: "var(--squadline)", "stroke-width": 1.6, "stroke-dasharray": "2 3" }, svg);
    }
    
    // Athlete rolling line
    const lineD = rs.map((p, i) => `${i ? "L" : "M"}${X(p.t)},${Y(p.r)}`).join("");
    el("path", { d: lineD, fill: "none", stroke: "var(--accent)", "stroke-width": 2.6, "stroke-linejoin": "round" }, svg);
    
    // Latest point circle & value callout
    const lastR = rs[rs.length - 1];
    el("circle", { cx: X(lastR.t), cy: Y(lastR.r), r: 5.5, fill: "var(--accent)", stroke: "var(--card)", "stroke-width": 2 }, svg);
    const dpv = j.unit === "cm" ? 1 : 0;
    el("text", { x: Math.min(W - R - 6, X(lastR.t)), y: Math.max(T + 12, Y(lastR.r) - 9), "text-anchor": "end", class: "ink", style: "font-weight:800;font-size:12px" }, svg).textContent = fmt(lastR.r, dpv) + " " + j.unit;
    
    // Update summary stat boxes
    const statsEl = document.getElementById("sc-j-stats");
    if (statsEl) {
      const sn = j.squad_now || {};
      const statItems = [
        ["Current (7-session mean)", `${fmt(lastR.r, dpv)} <span class="s">${j.unit}</span>`, `to ${fmtD(lastR.d)}`],
        ["Baseline", j.base != null ? `${fmt(j.base, dpv)} <span class="s">${j.unit}</span>` : "Ã¢ÂÂ", "median of prior sessions"],
        [`Squad median (${D.sex === "Male" ? "men" : "women"})`, sn.med != null ? `${fmt(sn.med, dpv)} <span class="s">${j.unit}</span>` : "Ã¢ÂÂ", sn.med != null ? `n ${sn.n} with a recent block` : `n ${sn.n || 0}`],
        ["Squad percentile", j.percentile != null ? ord(j.percentile) : "Ã¢ÂÂ", `of ${sn.n || "Ã¢ÂÂ"} ÃÂ· athlete included`]
      ];
      statsEl.innerHTML = statItems.map(([k, v, s]) => `<div><span class="k">${k}</span><span class="v">${v}</span> <span class="s">${s}</span></div>`).join("");
    }
    
    // Interactive mouse tracking
    const cross = el("line", { y1: T, y2: h - B, stroke: "var(--muted)", "stroke-width": 1, opacity: 0 }, svg);
    const dot = el("circle", { r: 6, fill: "var(--accent)", stroke: "var(--card)", "stroke-width": 2, opacity: 0 }, svg);
    const hit = el("rect", { x: L, y: T, width: Math.max(0, W - L - R), height: Math.max(0, h - T - B), fill: "transparent", class: "hit" }, svg);
    
    hit.addEventListener("mousemove", (e) => {
      let mx = e.offsetX;
      if (svg.getScreenCTM) {
        const pt = svg.createSVGPoint();
        pt.x = e.clientX;
        pt.y = e.clientY;
        const svgP = pt.matrixTransform(svg.getScreenCTM().inverse());
        mx = svgP.x;
      }
      let bi = 0, bd = 1e9;
      rs.forEach((p, i) => {
        const dd = Math.abs(X(p.t) - mx);
        if (dd < bd) { bd = dd; bi = i; }
      });
      const p = rs[bi];
      cross.setAttribute("x1", X(p.t)); cross.setAttribute("x2", X(p.t)); cross.setAttribute("opacity", .6);
      dot.setAttribute("cx", X(p.t)); dot.setAttribute("cy", Y(p.r)); dot.setAttribute("opacity", 1);
      const vsb = j.base != null ? p.r - j.base : null;
      const vsbTxt = vsb != null ? `<br>vs baseline: ${vsb > 0 ? "+" : ""}${fmt(vsb, 1)} (${vsb > 0 ? "+" : ""}${fmt(100 * vsb / j.base, 1)}%)` : "";
      showTip(e, `<b>${fmtD(p.d)}</b><br>${j.label}: <b>${fmt(p.r, 1)} ${j.unit}</b> (rolling mean)${vsbTxt}`);
    });
    hit.addEventListener("mouseleave", () => {
      hideTip();
      cross.setAttribute("opacity", 0);
      dot.setAttribute("opacity", 0);
    });
  }
  
  drawTrend();
  window.addEventListener("resize", () => {
    clearTimeout(window.__sc_jmp_r);
    window.__sc_jmp_r = setTimeout(drawTrend, 100);
  });
})();
</script>
</div>
'
  
  html <- sub("__SEX_LABEL__", sex_label, tpl, fixed = TRUE)
  html <- sub("__DATA_JSON__", json_data, html, fixed = TRUE)
  html
}



# Render Domestic Racing History section for Rowing Dashboard
render_domestic_racing_dashboard_html <- function(ath_name, races_df = NULL, athlete_id_df = NULL, boat_filter = "All") {
  if (is.null(races_df) || nrow(races_df) == 0) {
    races_df <- load_domestic_races()
  }
  
  if (is.null(athlete_id_df) || nrow(athlete_id_df) == 0) {
    if (file.exists("data/athletes.csv")) {
      athlete_id_df <- tryCatch(readr::read_csv("data/athletes.csv", show_col_types = FALSE), error = function(e) NULL)
    }
  }
  
  if (is.null(ath_name) || !nzchar(ath_name)) {
    return('<div class="sc-card"><div class="callout callout-info" style="margin:20px 0;background:#fff;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;"><h4 style="color:#001550;margin-top:0;">No Athlete Selected</h4><p style="color:#5B6478;margin-bottom:0;">Please select an athlete from the sidebar to view domestic racing records.</p></div></div>')
  }
  
  ath_id <- NA
  if (!is.null(athlete_id_df) && "name" %in% names(athlete_id_df)) {
    match_row <- athlete_id_df[tolower(trimws(athlete_id_df$name)) == tolower(trimws(ath_name)), ]
    if (nrow(match_row) > 0 && "athlete_id" %in% names(match_row)) {
      ath_id <- as.character(match_row$athlete_id[1])
    }
  }
  
  ath_races <- data.frame()
  if (!is.na(ath_id) && !is.null(races_df) && nrow(races_df) > 0 && "athlete_id" %in% names(races_df)) {
    ath_races <- races_df[as.character(races_df$athlete_id) == as.character(aid <- ath_id), ]
  }
  
  if (nrow(ath_races) == 0) {
    return(sprintf(
      '<div class="sc-card" style="padding:20px;background:#fff;border-radius:8px;box-shadow:0 2px 8px rgba(0,0,0,0.06);margin-bottom:20px;">
         <div class="callout callout-info" style="margin:0;background:#F8FAFC;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;">
           <h4 style="color:#001550;margin-top:0;">No Domestic Race Results Recorded</h4>
           <p style="color:#5B6478;margin-bottom:0;">No domestic championship or time-trial results found for <strong>%s</strong> (Athlete ID: %s).</p>
         </div>
       </div>',
      htmltools::htmlEscape(ath_name),
      ifelse(is.na(ath_id), "Unmatched", ath_id)
    ))
  }

  # Apply boat class filter if selected
  if (!is.null(boat_filter) && nzchar(boat_filter) && boat_filter != "All") {
    ath_races <- ath_races[!is.na(ath_races$event) & ath_races$event == boat_filter, ]
    if (nrow(ath_races) == 0) {
      return(sprintf(
        '<div class="sc-card" style="padding:20px;background:#fff;border-radius:8px;box-shadow:0 2px 8px rgba(0,0,0,0.06);margin-bottom:20px;">
           <div class="callout callout-info" style="margin:0;background:#F8FAFC;border-left:4px solid #00B0F0;padding:15px;border-radius:4px;">
             <h4 style="color:#001550;margin-top:0;">No Races Found for Boat Class</h4>
             <p style="color:#5B6478;margin-bottom:0;">No domestic race results found for <strong>%s</strong> in boat class <strong>%s</strong>.</p>
           </div>
         </div>',
        htmltools::htmlEscape(ath_name),
        htmltools::htmlEscape(boat_filter)
      ))
    }
  }
  
  # Format calculations
  time_to_fmt <- function(secs) {
    if (is.na(secs) || !is.finite(secs) || secs <= 0) return("Ã¢ÂÂ")
    m <- secs %/% 60
    s <- secs %% 60
    sprintf("%02d:%04.1f", as.integer(m), s)
  }
  
  total_races <- nrow(ath_races)
  a_finals <- ath_races[ath_races$final == "A" | ath_races$final == "Final", ]
  if (nrow(a_finals) == 0) a_finals <- ath_races
  
  n_wins <- sum(a_finals$place == 1, na.rm = TRUE)
  n_podiums <- sum(a_finals$place %in% c(1, 2, 3), na.rm = TRUE)
  
  valid_times <- ath_races[!is.na(ath_races$time_s) & ath_races$time_s > 0, ]
  best_row <- if (nrow(valid_times) > 0) valid_times[order(valid_times$time_s), ][1, ] else NULL
  best_time_str <- if (!is.null(best_row)) time_to_fmt(best_row$time_s) else "Ã¢ÂÂ"
  best_event_str <- if (!is.null(best_row)) best_row$event else ""
  
  # Calculate approximate % GMS if not present
  # Standard benchmarks in seconds: M1X: 390.7, W1X: 427.7, M2-: 368.5, W2-: 407.4, M4-: 337.9, W4-: 374.4, M8+: 318.7, W8+: 353.0
  get_gms_sec <- function(ev) {
    ev_u <- toupper(gsub("[^A-Z0-9+-]", "", as.character(ev)))
    switch(ev_u,
      "M1X" = 390.7, "W1X" = 427.7,
      "LM1X" = 399.6, "LW1X" = 443.4,
      "M2-" = 368.5, "W2-" = 407.4,
      "M2X" = 359.7, "W2X" = 397.3,
      "LM2X" = 365.3, "LW2X" = 400.5,
      "M4-" = 337.9, "W4-" = 374.4,
      "M4X" = 332.0, "W4X" = 365.1,
      "M8+" = 318.7, "W8+" = 353.0,
      380.0
    )
  }
  
  ath_races$calc_gms <- vapply(seq_len(nrow(ath_races)), function(i) {
    if ("pct_gms" %in% names(ath_races) && !is.na(ath_races$pct_gms[i]) && ath_races$pct_gms[i] > 0) {
      return(as.numeric(ath_races$pct_gms[i]))
    }
    ref <- get_gms_sec(ath_races$event[i])
    ts <- ath_races$time_s[i]
    if (!is.na(ts) && ts > 0) round((ref / ts) * 100, 1) else NA_real_
  }, numeric(1))
  
  peak_gms <- if (any(!is.na(ath_races$calc_gms))) max(ath_races$calc_gms, na.rm = TRUE) else NA_real_
  peak_gms_str <- if (!is.na(peak_gms)) paste0(sprintf("%.1f", peak_gms), "%") else "Ã¢ÂÂ"
  
  # KPI Row HTML
  kpi_html <- sprintf('
    <div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(200px,1fr));gap:15px;margin-bottom:20px;">
      <div style="background:#F0F4FA;padding:16px;border-radius:6px;border-left:4px solid #0024D3;">
        <div style="font-size:12px;font-weight:700;color:#5B6478;text-transform:uppercase;letter-spacing:0.5px;">Domestic Starts</div>
        <div style="font-size:26px;font-weight:800;color:#001550;margin-top:4px;">%d <span style="font-size:14px;font-weight:500;color:#78829D;">Races</span></div>
        <div style="font-size:12px;color:#5B6478;margin-top:2px;">NSW Champs & Nationals</div>
      </div>
      <div style="background:#FFF9EB;padding:16px;border-radius:6px;border-left:4px solid #E89B0C;">
        <div style="font-size:12px;font-weight:700;color:#5B6478;text-transform:uppercase;letter-spacing:0.5px;">Podiums & Wins</div>
        <div style="font-size:26px;font-weight:800;color:#001550;margin-top:4px;">%d <span style="font-size:14px;font-weight:500;color:#78829D;">(%d Wins)</span></div>
        <div style="font-size:12px;color:#5B6478;margin-top:2px;">in A-Finals</div>
      </div>
      <div style="background:#EEFAF3;padding:16px;border-radius:6px;border-left:4px solid #1E9E5A;">
        <div style="font-size:12px;font-weight:700;color:#5B6478;text-transform:uppercase;letter-spacing:0.5px;">Season Best 2000m</div>
        <div style="font-size:26px;font-weight:800;color:#001550;margin-top:4px;">%s</div>
        <div style="font-size:12px;color:#5B6478;margin-top:2px;">%s</div>
      </div>
      <div style="background:#F6F0FD;padding:16px;border-radius:6px;border-left:4px solid #7B2CBF;">
        <div style="font-size:12px;font-weight:700;color:#5B6478;text-transform:uppercase;letter-spacing:0.5px;">Peak %% GMS</div>
        <div style="font-size:26px;font-weight:800;color:#001550;margin-top:4px;">%s</div>
        <div style="font-size:12px;color:#5B6478;margin-top:2px;">vs Gold Medal Standard</div>
      </div>
    </div>',
    total_races,
    n_podiums, n_wins,
    best_time_str, best_event_str,
    peak_gms_str
  )
  
  # Table Rows HTML
  # Sort table: Regatta in order (1. AUS Champs, 2. NSW State Champs, 3. Small Boat Regatta, then others),
  # then date descending (most recent at top)
  get_regatta_rank <- function(reg_vec) {
    vapply(as.character(reg_vec), function(r) {
      if (is.na(r) || !nzchar(trimws(r))) return(99L)
      r_low <- tolower(trimws(r))
      if (grepl("aus|nation", r_low)) {
        1L
      } else if (grepl("state", r_low)) {
        2L
      } else if (grepl("small|sbr", r_low)) {
        3L
      } else {
        4L
      }
    }, integer(1), USE.NAMES = FALSE)
  }

  parsed_dates <- to_date(ath_races$date)
  reg_ranks <- get_regatta_rank(ath_races$regatta)
  
  ath_races <- ath_races[order(reg_ranks, as.character(ath_races$regatta), -as.numeric(parsed_dates), na.last = TRUE), ]
  
  rows_html <- vapply(seq_len(nrow(ath_races)), function(i) {
    r <- ath_races[i, ]
    pl <- as.integer(r$place)
    
    badge_style <- if (!is.na(pl) && pl == 1) {
      "background:#FFF3CD;color:#856404;font-weight:700;padding:3px 8px;border-radius:12px;border:1px solid #FFEEBA;"
    } else if (!is.na(pl) && pl == 2) {
      "background:#E2E3E5;color:#383D41;font-weight:700;padding:3px 8px;border-radius:12px;border:1px solid #D6D8DB;"
    } else if (!is.na(pl) && pl == 3) {
      "background:#F8D7DA;color:#721C24;font-weight:700;padding:3px 8px;border-radius:12px;border:1px solid #F5C6CB;"
    } else {
      "background:#F8FAFC;color:#5B6478;padding:3px 8px;border-radius:12px;"
    }
    
    date_val <- to_date(r$date)
    date_disp <- if (!is.na(date_val)) format(date_val, "%d/%m/%Y") else as.character(r$date)
    margin_disp <- if (is.na(r$margin_s) || r$margin_s == 0) "Ã¢ÂÂ" else sprintf("+%.2fs", r$margin_s)
    time_disp <- time_to_fmt(r$time_s)
    gms_disp <- if (!is.na(r$calc_gms)) paste0(sprintf("%.1f", r$calc_gms), "%") else "Ã¢ÂÂ"
    
    sprintf(
      '<tr>
         <td style="padding:10px 12px;border-bottom:1px solid #E3E8F0;font-weight:600;color:#141B2D;">%s</td>
         <td style="padding:10px 12px;border-bottom:1px solid #E3E8F0;color:#2C3E50;">%s</td>
         <td style="padding:10px 12px;border-bottom:1px solid #E3E8F0;font-weight:600;color:#0024D3;">%s</td>
         <td style="padding:10px 12px;border-bottom:1px solid #E3E8F0;text-align:center;"><span style="%s">%d</span></td>
         <td style="padding:10px 12px;border-bottom:1px solid #E3E8F0;font-family:monospace;font-weight:700;color:#001550;">%s</td>
         <td style="padding:10px 12px;border-bottom:1px solid #E3E8F0;color:#5B6478;">%s</td>
         <td style="padding:10px 12px;border-bottom:1px solid #E3E8F0;font-weight:700;color:#1E9E5A;">%s</td>
       </tr>',
      htmltools::htmlEscape(date_disp),
      htmltools::htmlEscape(as.character(r$regatta)),
      htmltools::htmlEscape(as.character(r$event)),
      badge_style,
      pl,
      time_disp,
      margin_disp,
      gms_disp
    )
  }, character(1))
  
  table_html <- sprintf('
    <div style="background:#fff;border-radius:8px;box-shadow:0 1px 4px rgba(0,0,0,0.05);overflow-x:auto;">
      <table style="width:100%%;border-collapse:collapse;font-size:13px;text-align:left;">
        <thead>
          <tr style="background:#F8FAFC;border-bottom:2px solid #E3E8F0;color:#5B6478;text-transform:uppercase;font-size:11px;letter-spacing:0.5px;">
            <th style="padding:10px 12px;">Date</th>
            <th style="padding:10px 12px;">Regatta</th>
            <th style="padding:10px 12px;">Event / Boat</th>
            <th style="padding:10px 12px;text-align:center;">Place</th>
            <th style="padding:10px 12px;">Official Time</th>
            <th style="padding:10px 12px;">Margin</th>
            <th style="padding:10px 12px;">%% GMS</th>
          </tr>
        </thead>
        <tbody>
          %s
        </tbody>
      </table>
    </div>',
    paste(rows_html, collapse = "\n")
  )
  
  boat_tag <- if (!is.null(boat_filter) && nzchar(boat_filter) && boat_filter != "All") {
    sprintf("%s ÃÂ· %s", htmltools::htmlEscape(ath_name), htmltools::htmlEscape(boat_filter))
  } else {
    sprintf("%s ÃÂ· All Boat Classes", htmltools::htmlEscape(ath_name))
  }
  
  full_html <- sprintf('
    <div class="sc-card" style="padding:22px;background:#fff;border-radius:8px;box-shadow:0 2px 8px rgba(0,0,0,0.06);margin-bottom:20px;">
      <div style="display:flex;justify-content:space-between;align-items:center;margin-bottom:18px;">
        <h3 style="margin:0;font-size:18px;font-weight:800;color:#001550;">Domestic Racing History &amp; Regatta Results</h3>
        <span style="font-size:12px;color:#5B6478;background:#F0F4FA;padding:4px 10px;border-radius:12px;font-weight:600;">%s</span>
      </div>
      %s
      <h4 style="margin:20px 0 10px 0;font-size:14px;font-weight:700;color:#001550;">Competitive Regatta Record</h4>
      %s
    </div>',
    boat_tag,
    kpi_html,
    table_html
  )
  
  full_html
}


# ==============================================================================
# SQLite Database Helpers (Domestic Races, Physiology Profile & Comments)
# ==============================================================================

# Path to SQLite Domestic Race database
get_domestic_race_db_path <- function() {
  LUDIS_KEY <- Sys.getenv("LUDIS_API_TOKEN")
  dataset_id <- "90c3600"
  filename <- "Rowing_Domestic_Race.db"
  dataset_url = "https://prod-backend.ludisanalytics.com/v2/api/ludisurl/%s?filePath=%s"
  url_file <- sprintf(dataset_url, dataset_id, filename)
  resp <- request(url_file) |> 
    req_headers(`x-api-key` = LUDIS_KEY) |> 
    req_perform()
  return(resp_body_string(resp))
}

load_domestic_races <- function(path_to_db = get_domestic_race_db_path()) {
  if (!file.exists(path_to_db)) return(data.frame())
  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), path_to_db, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
  if (is.null(con)) return(data.frame())
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  df <- tryCatch(DBI::dbGetQuery(con, "
    SELECT
      CAST(athlete_id AS TEXT) AS athlete_id,
      date,
      regatta,
      boat_class AS event,
      final,
      place,
      time_s,
      margin_s,
      pct_gms
    FROM domestic_races
    WHERE final = 'A'
    ORDER BY athlete_id ASC, date ASC
  "), error = function(e) data.frame())

  if (nrow(df) > 0 && "date" %in% names(df)) {
    df$date <- to_date(df$date)
  }
  df
}

load_domestic_finals_benchmarks <- function(path_to_db = get_domestic_race_db_path()) {
  if (!file.exists(path_to_db)) return(data.frame())
  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), path_to_db, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
  if (is.null(con)) return(data.frame())
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tryCatch(DBI::dbGetQuery(con, "
    SELECT
      regatta,
      boat_class AS event,
      age_category,
      ROUND(AVG(CASE WHEN place = 1 THEN time_s END), 1) AS avg_gold_s,
      ROUND(AVG(time_s), 1) AS avg_finalist_s,
      ROUND(AVG(CASE WHEN place = 1 THEN pct_prog END), 1) AS avg_gold_pct,
      ROUND(AVG(pct_prog), 1) AS avg_finalist_pct,
      COUNT(DISTINCT season) AS n_seasons,
      COUNT(*) AS n_records
    FROM domestic_finals_records
    WHERE time_s IS NOT NULL AND time_s > 0 AND pct_prog IS NOT NULL
    GROUP BY regatta, boat_class, age_category
  "), error = function(e) data.frame())
}

build_domestic_racing_plot <- function(ath_name, races_df, finals_bm_df, athlete_id_df,
                                       boat_filter = "All", age_standard = "Open / SNR") {
  if (is.null(ath_name) || !nzchar(ath_name) || is.null(races_df) || nrow(races_df) == 0) {
    return(NULL)
  }

  ath_id <- NA_character_
  if (!is.null(athlete_id_df) && "name" %in% names(athlete_id_df)) {
    m <- athlete_id_df[tolower(trimws(athlete_id_df$name)) == tolower(trimws(ath_name)), , drop = FALSE]
    if (nrow(m) > 0) ath_id <- as.character(m$athlete_id[1])
  }
  if (is.na(ath_id)) return(NULL)

  ath_races <- races_df[as.character(races_df$athlete_id) == ath_id, , drop = FALSE]
  if (!is.null(boat_filter) && nzchar(boat_filter) && boat_filter != "All") {
    ath_races <- ath_races[!is.na(ath_races$event) & ath_races$event == boat_filter, , drop = FALSE]
  }
  if (nrow(ath_races) == 0) return(NULL)

  time_to_fmt <- function(secs) {
    vapply(secs, function(s) {
      if (is.na(s) || !is.finite(s) || s <= 0) return("–")
      sprintf("%02d:%04.1f", as.integer(s %/% 60), s %% 60)
    }, character(1), USE.NAMES = FALSE)
  }

  get_gms_sec <- function(ev) {
    ev_u <- toupper(gsub("[^A-Z0-9+-]", "", as.character(ev)))
    switch(ev_u,
      "M1X" = 390.7, "W1X" = 427.7, "LM1X" = 399.6, "LW1X" = 443.4,
      "M2-" = 368.5, "W2-" = 407.4, "M2X" = 359.7, "W2X" = 397.3,
      "LM2X" = 365.3, "LW2X" = 400.5, "M4-" = 337.9, "W4-" = 374.4,
      "M4X" = 332.0, "W4X" = 365.1, "M8+" = 318.7, "W8+" = 353.0, 380.0
    )
  }

  ath_races$date <- to_date(ath_races$date)
  ath_races$calc_gms <- vapply(seq_len(nrow(ath_races)), function(i) {
    if ("pct_gms" %in% names(ath_races) && !is.na(ath_races$pct_gms[i]) && ath_races$pct_gms[i] > 0) {
      return(as.numeric(ath_races$pct_gms[i]))
    }
    ref <- get_gms_sec(ath_races$event[i])
    ts <- ath_races$time_s[i]
    if (!is.na(ts) && ts > 0) round((ref / ts) * 100, 1) else NA_real_
  }, numeric(1))
  ath_races <- ath_races[!is.na(ath_races$calc_gms), , drop = FALSE]
  if (nrow(ath_races) == 0) return(NULL)

  reg_rank_fn <- function(r) {
    r_low <- tolower(trimws(as.character(r)))
    ifelse(grepl("aus|nation", r_low), 1L,
      ifelse(grepl("state", r_low), 2L,
        ifelse(grepl("small|sbr", r_low), 3L, 4L)))
  }
  reg_short_fn <- function(r) {
    r_low <- tolower(trimws(as.character(r)))
    ifelse(grepl("aus|nation", r_low), "AUS Champs",
      ifelse(grepl("state", r_low), "NSW State",
        ifelse(grepl("small|sbr", r_low), "Small Boat", as.character(r))))
  }

  ath_races$reg_rank  <- reg_rank_fn(ath_races$regatta)
  ath_races$reg_short <- reg_short_fn(ath_races$regatta)
  ath_races$event_key <- paste0(ath_races$regatta, "||", ath_races$event)
  ath_races$event_lbl <- paste0(ath_races$reg_short, "<br><b>", ath_races$event, "</b>")

  # Ordered unique events
  ev_meta <- ath_races %>%
    distinct(event_key, regatta, event, reg_rank, event_lbl) %>%
    arrange(reg_rank, event) %>%
    mutate(x_pos = seq_len(n()))

  # Join Gold Medal & Finalist benchmarks for selected age standard (with boat-class fallback)
  bm_sub <- if (!is.null(finals_bm_df) && nrow(finals_bm_df) > 0) {
    finals_bm_df %>% dplyr::filter(age_category == age_standard)
  } else data.frame()

  if (nrow(bm_sub) > 0) {
    bm_fallback <- bm_sub %>%
      group_by(event) %>%
      summarise(
        fb_gold_s       = round(mean(avg_gold_s, na.rm = TRUE), 1),
        fb_finalist_s   = round(mean(avg_finalist_s, na.rm = TRUE), 1),
        fb_gold_pct     = round(mean(avg_gold_pct, na.rm = TRUE), 1),
        fb_finalist_pct = round(mean(avg_finalist_pct, na.rm = TRUE), 1),
        fb_seasons      = max(n_seasons, na.rm = TRUE),
        .groups = "drop"
      )
    ev_bm <- ev_meta %>%
      left_join(bm_sub %>% select(regatta, event, avg_gold_s, avg_finalist_s, avg_gold_pct, avg_finalist_pct, n_seasons),
                by = c("regatta", "event")) %>%
      left_join(bm_fallback, by = "event") %>%
      mutate(
        is_fallback      = is.na(avg_gold_pct) & !is.na(fb_gold_pct),
        avg_gold_s       = coalesce(avg_gold_s, fb_gold_s),
        avg_finalist_s   = coalesce(avg_finalist_s, fb_finalist_s),
        avg_gold_pct     = coalesce(avg_gold_pct, fb_gold_pct),
        avg_finalist_pct = coalesce(avg_finalist_pct, fb_finalist_pct),
        n_seasons        = coalesce(n_seasons, fb_seasons)
      )
  } else {
    ev_bm <- ev_meta %>%
      mutate(is_fallback = FALSE, avg_gold_s = NA_real_, avg_finalist_s = NA_real_,
             avg_gold_pct = NA_real_, avg_finalist_pct = NA_real_, n_seasons = NA_integer_)
  }

  # Attach x_pos, benchmarks, latest flag, rating, and slight horizontal spread for overlapping points
  plot_df <- ath_races %>%
    left_join(ev_bm %>% select(event_key, x_pos, avg_gold_s, avg_finalist_s, avg_gold_pct, avg_finalist_pct),
              by = "event_key") %>%
    group_by(event_key) %>%
    arrange(date, .by_group = TRUE) %>%
    mutate(
      row_in_ev = row_number(),
      n_in_ev   = n(),
      is_latest = (row_in_ev == n_in_ev),
      x_jitter  = if_else(
        is_latest,
        x_pos,
        x_pos + (((row_in_ev - 1) / pmax(n_in_ev - 1, 1)) - 0.5) * 0.24
      )
    ) %>%
    ungroup() %>%
    mutate(
      diff_gold_pct = round(calc_gms - avg_gold_pct, 1),
      diff_fin_pct  = round(calc_gms - avg_finalist_pct, 1),
      rating_tier   = case_when(
        !is.na(avg_gold_pct) & calc_gms >= avg_gold_pct ~ "Gold Standard (≥ Avg Gold)",
        !is.na(avg_finalist_pct) & calc_gms >= avg_finalist_pct ~ "A-Finalist Zone (Finalist–Gold)",
        TRUE ~ "Below Avg Finalist"
      ),
      date_lbl = ifelse(!is.na(date), format(date, "%d %b %Y"), as.character(date)),
      age_lbl  = if ("age_category" %in% names(.)) coalesce(as.character(age_category), "–") else "–",
      hover_txt = paste0(
        "<b>", regatta, " — ", event, "</b>", ifelse(is_latest, " <i>(Latest)</i>", ""), "<br>",
        "Date: ", date_lbl, " (", age_lbl, ")<br>",
        "Place: <b>", place, "</b> · Time: <b>", time_to_fmt(time_s), "</b><br>",
        "% GMS: <b>", sprintf("%.1f%%", calc_gms), "</b><br>",
        ifelse(!is.na(avg_gold_pct),
               paste0("vs Avg Gold (", sprintf("%.1f%%", avg_gold_pct), "): <b>",
                      sprintf("%+.1f%%", diff_gold_pct), "</b><br>"), ""),
        ifelse(!is.na(avg_finalist_pct),
               paste0("vs Avg Finalist (", sprintf("%.1f%%", avg_finalist_pct), "): <b>",
                      sprintf("%+.1f%%", diff_fin_pct), "</b><br>"), ""),
        "Rating: <b>", rating_tier, "</b>"
      )
    )

  # Build shaded Medal Zone shapes (Avg Finalist to Avg Gold) per event
  zone_shapes <- list()
  for (i in seq_len(nrow(ev_bm))) {
    b <- ev_bm[i, ]
    if (!is.na(b$avg_finalist_pct) && !is.na(b$avg_gold_pct)) {
      zone_shapes[[length(zone_shapes) + 1]] <- list(
        type = "rect",
        xref = "x", yref = "y",
        x0 = b$x_pos - 0.28, x1 = b$x_pos + 0.28,
        y0 = b$avg_finalist_pct, y1 = b$avg_gold_pct,
        fillcolor = "rgba(212, 175, 55, 0.16)",
        line = list(color = "rgba(212, 175, 55, 0.35)", width = 1),
        layer = "below"
      )
    }
  }

  # Optional 100% GMS reference line if within visible y range
  y_all <- c(plot_df$calc_gms, ev_bm$avg_gold_pct, ev_bm$avg_finalist_pct)
  y_min <- floor(min(y_all, na.rm = TRUE) - 1.5)
  y_max <- ceiling(max(y_all, na.rm = TRUE) + 1.5)
  if (y_max >= 99.5) {
    zone_shapes[[length(zone_shapes) + 1]] <- list(
      type = "line", xref = "paper", yref = "y",
      x0 = 0, x1 = 1, y0 = 100, y1 = 100,
      line = list(color = "#00B0F0", width = 1.2, dash = "dot"),
      layer = "below"
    )
  }

  p <- plotly::plot_ly()

  # 1. Avg A-Finalist benchmark markers
  bm_valid <- ev_bm[!is.na(ev_bm$avg_finalist_pct), , drop = FALSE]
  if (nrow(bm_valid) > 0) {
    fin_hover <- paste0(
      "<b>Avg A-Finalist (", age_standard, ")</b><br>",
      bm_valid$regatta, " — ", bm_valid$event,
      ifelse(bm_valid$is_fallback, " <i>(boat-class avg)</i>", ""), "<br>",
      "Avg Time (Places 1–6): <b>", time_to_fmt(bm_valid$avg_finalist_s), "</b><br>",
      "Avg % GMS: <b>", sprintf("%.1f%%", bm_valid$avg_finalist_pct), "</b>",
      ifelse(!is.na(bm_valid$n_seasons), paste0(" (", bm_valid$n_seasons, " seasons)"), "")
    )
    gold_hover <- paste0(
      "<b>Avg Gold Medal (", age_standard, ")</b><br>",
      bm_valid$regatta, " — ", bm_valid$event,
      ifelse(bm_valid$is_fallback, " <i>(boat-class avg)</i>", ""), "<br>",
      "Avg Winning Time: <b>", time_to_fmt(bm_valid$avg_gold_s), "</b><br>",
      "Avg % GMS: <b>", sprintf("%.1f%%", bm_valid$avg_gold_pct), "</b>",
      ifelse(!is.na(bm_valid$n_seasons), paste0(" (", bm_valid$n_seasons, " seasons)"), "")
    )

    p <- p %>%
      plotly::add_trace(
        x = bm_valid$x_pos, y = bm_valid$avg_finalist_pct,
        type = "scatter", mode = "markers",
        name = paste0("Avg A-Finalist (", age_standard, ")"),
        text = fin_hover, hoverinfo = "text",
        marker = list(symbol = "line-ew", size = 18, color = "#64748B", line = list(color = "#64748B", width = 3))
      ) %>%
      plotly::add_trace(
        x = bm_valid$x_pos, y = bm_valid$avg_gold_pct,
        type = "scatter", mode = "markers",
        name = paste0("Avg Gold Medal (", age_standard, ")"),
        text = gold_hover, hoverinfo = "text",
        marker = list(symbol = "diamond", size = 10, color = "#D4AF37", line = list(color = "#8A6D0B", width = 1.5))
      )
  }

  # 2. Earlier athlete performances (context cloud)
  earlier_df <- plot_df[!plot_df$is_latest, , drop = FALSE]
  if (nrow(earlier_df) > 0) {
    p <- p %>%
      plotly::add_trace(
        x = earlier_df$x_jitter, y = earlier_df$calc_gms,
        type = "scatter", mode = "markers",
        name = "Earlier Races",
        text = earlier_df$hover_txt, hoverinfo = "text",
        marker = list(size = 8, color = "rgba(91, 141, 239, 0.55)", line = list(color = "#3B6FD8", width = 1))
      )
  }

  # 3. Latest performance per event, color-coded by rating tier
  latest_df <- plot_df[plot_df$is_latest, , drop = FALSE]
  tier_specs <- list(
    list(tier = "Gold Standard (≥ Avg Gold)",      col = "#1E9E5A", label = "Latest — ≥ Avg Gold"),
    list(tier = "A-Finalist Zone (Finalist–Gold)", col = "#0024D3", label = "Latest — Finalist–Gold Zone"),
    list(tier = "Below Avg Finalist",              col = "#E89B0C", label = "Latest — Below Avg Finalist")
  )
  for (sp in tier_specs) {
    sub <- latest_df[latest_df$rating_tier == sp$tier, , drop = FALSE]
    if (nrow(sub) > 0) {
      p <- p %>%
        plotly::add_trace(
          x = sub$x_jitter, y = sub$calc_gms,
          type = "scatter", mode = "markers",
          name = sp$label,
          text = sub$hover_txt, hoverinfo = "text",
          marker = list(size = 13, color = sp$col, line = list(color = "#FFFFFF", width = 2))
        )
    }
  }

  p %>%
    plotly::layout(
      title = list(
        text = sprintf("<b>%s — Domestic Performance vs. %s Event Benchmarks</b><br><sup style='color:#5B6478;'>Shaded gold band = Avg A-Finalist to Avg Gold Medal window (10-yr domestic finals) · Higher %% GMS = faster</sup>",
                       ath_name, age_standard),
        x = 0.01, xanchor = "left", font = list(size = 14, color = "#001550")
      ),
      xaxis = list(
        title = "",
        tickmode = "array",
        tickvals = ev_bm$x_pos,
        ticktext = ev_bm$event_lbl,
        range = c(0.4, nrow(ev_bm) + 0.6),
        showgrid = FALSE,
        zeroline = FALSE
      ),
      yaxis = list(
        title = "% Gold Medal Standard (% GMS)",
        ticksuffix = "%",
        range = c(y_min, y_max),
        gridcolor = "#EEF2F7",
        zeroline = FALSE
      ),
      shapes = zone_shapes,
      legend = list(
        orientation = "h", x = 0.5, xanchor = "center", y = -0.22,
        font = list(size = 11, color = "#1E293B")
      ),
      margin = list(t = 65, b = 90, l = 60, r = 20),
      plot_bgcolor = "#FFFFFF",
      paper_bgcolor = "#FFFFFF",
      hoverlabel = list(bgcolor = "#FFFFFF", bordercolor = "#CBD5E1", font = list(size = 12, color = "#0F172A"))
    ) %>%
    plotly::config(displayModeBar = FALSE)
}

# Path to SQLite Dashboard database
get_dashboard_db_path <- function() {
  LUDIS_KEY <- Sys.getenv("LUDIS_API_TOKEN")
  dataset_id <- "90c3600"
  filename <- "Rowing_Dashboard.db"
  dataset_url = "https://prod-backend.ludisanalytics.com/v2/api/ludisurl/%s?filePath=%s"
  url_file <- sprintf(dataset_url, dataset_id, filename)
  resp <- request(url_file) |> 
    req_headers(`x-api-key` = LUDIS_KEY) |> 
    req_perform()
  return(resp_body_string(resp))
}

init_dashboard_db <- function(db_path = get_dashboard_db_path()) {
  dir.create(dirname(db_path), recursive = TRUE, showWarnings = FALSE)
  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), db_path), error = function(e) NULL)
  if (is.null(con)) return(FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS athlete_profile (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      name TEXT NOT NULL,
      sex TEXT,
      date TEXT,
      Test TEXT,
      Name_Label TEXT,
      Power REAL,
      Score REAL,
      Split TEXT,
      Time_or_Split TEXT
    );
  ")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS practitioner_comments (
      comment_id INTEGER PRIMARY KEY AUTOINCREMENT,
      athlete_id TEXT NOT NULL,
      athlete_name TEXT,
      section TEXT NOT NULL,
      comment TEXT NOT NULL,
      author TEXT DEFAULT '',
      created_at TEXT NOT NULL
    );
  ")
  DBI::dbExecute(con, "
    CREATE INDEX IF NOT EXISTS idx_comments_ath_sec
      ON practitioner_comments (athlete_id, section, created_at DESC);
  ")
  TRUE
}

load_athlete_profile <- function(db_path = get_dashboard_db_path()) {
  if (!file.exists(db_path)) return(data.frame())
  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
  if (is.null(con)) return(data.frame())
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  df <- tryCatch(DBI::dbGetQuery(con, "
    SELECT name, sex, date, Test, Name_Label, Power, Score, Split, Time_or_Split
    FROM athlete_profile
  "), error = function(e) data.frame())

  if (nrow(df) > 0 && "date" %in% names(df)) {
    df$date <- to_date(df$date)
  }
  df
}

load_practitioner_comments <- function(db_path = get_dashboard_db_path()) {
  if (!file.exists(db_path)) {
    return(data.frame(
      comment_id = integer(0), athlete_id = character(0), athlete_name = character(0),
      section = character(0), comment = character(0), author = character(0),
      created_at = character(0), stringsAsFactors = FALSE
    ))
  }
  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
  if (is.null(con)) {
    return(data.frame(
      comment_id = integer(0), athlete_id = character(0), athlete_name = character(0),
      section = character(0), comment = character(0), author = character(0),
      created_at = character(0), stringsAsFactors = FALSE
    ))
  }
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  df <- tryCatch(DBI::dbGetQuery(con, "
    SELECT comment_id, CAST(athlete_id AS TEXT) AS athlete_id, athlete_name,
           section, comment, author, created_at
    FROM practitioner_comments
    ORDER BY created_at DESC, comment_id DESC
  "), error = function(e) data.frame(
    comment_id = integer(0), athlete_id = character(0), athlete_name = character(0),
    section = character(0), comment = character(0), author = character(0),
    created_at = character(0), stringsAsFactors = FALSE
  ))
  df
}

add_practitioner_comment <- function(athlete_id, athlete_name, section, comment, author = "", db_path = get_dashboard_db_path()) {
  comment_clean <- trimws(as.character(comment %||% ""))
  if (!nzchar(comment_clean) || is.na(athlete_id) || !nzchar(as.character(athlete_id))) return(FALSE)

  init_dashboard_db(db_path)
  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), db_path), error = function(e) NULL)
  if (is.null(con)) return(FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  res <- tryCatch({
    DBI::dbExecute(con, "
      INSERT INTO practitioner_comments (athlete_id, athlete_name, section, comment, author, created_at)
      VALUES (?, ?, ?, ?, ?, ?)
    ", params = list(
      as.character(athlete_id),
      as.character(athlete_name %||% ""),
      as.character(section),
      comment_clean,
      trimws(as.character(author %||% "")),
      ts
    ))
    TRUE
  }, error = function(e) FALSE)
  res
}

delete_practitioner_comments <- function(athlete_id, section, db_path = get_dashboard_db_path()) {
  if (is.na(athlete_id) || !nzchar(as.character(athlete_id)) || !file.exists(db_path)) return(FALSE)

  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), db_path), error = function(e) NULL)
  if (is.null(con)) return(FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tryCatch({
    DBI::dbExecute(con, "
      DELETE FROM practitioner_comments
      WHERE CAST(athlete_id AS TEXT) = ? AND section = ?
    ", params = list(as.character(athlete_id), as.character(section)))
    TRUE
  }, error = function(e) FALSE)
}


# ==============================================================================
# Reusable Shiny Module: Area Practitioner Comments Panel
# ==============================================================================

comments_panel_ui <- function(id, area_label = "Area") {
  ns <- shiny::NS(id)
  shiny::div(
    class = "sc-card",
    style = "margin-top: 16px; padding: 18px 20px; background: #fff; border-radius: 8px; box-shadow: 0 2px 8px rgba(0,0,0,0.06); border-top: 3px solid #001550;",
    shiny::div(
      style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:12px;",
      shiny::tags$h4(
        style = "margin:0; font-size:15px; font-weight:700; color:#001550;",
        paste0("Practitioner Comments Ã¢ÂÂ ", area_label)
      )
    ),
    shiny::uiOutput(ns("comments_list")),
    shiny::tags$hr(style = "margin: 14px 0 12px 0; border-top: 1px solid #E5EAF2;"),
    shiny::div(
      shiny::textAreaInput(
        ns("new_comment"),
        label = NULL,
        placeholder = paste0("Add a new ", tolower(area_label), " comment for this athlete..."),
        rows = 2,
        width = "100%"
      ),
      shiny::div(
        style = "display:flex; gap:10px; align-items:center; justify-content:flex-end; flex-wrap:wrap; margin-top:6px;",
        shiny::div(
          style = "width: 220px;",
          shiny::textInput(ns("author_name"), label = NULL, placeholder = "Practitioner name (optional)", width = "100%")
        ),
        shiny::actionButton(
          ns("delete_comments"),
          label = "Delete Comments",
          class = "btn-default",
          style = "color:#C8102E; border-color:#E5B3BA; font-weight:600; margin-bottom:15px;"
        ),
        shiny::actionButton(
          ns("submit_comment"),
          label = "Submit Comment",
          class = "btn-primary",
          style = "background-color:#001550; border-color:#001550; font-weight:600; margin-bottom:15px;"
        )
      )
    )
  )
}

comments_panel_server <- function(id, section, athlete_name_r, athlete_id_df, comments_rv) {
  shiny::moduleServer(id, function(input, output, session) {

    current_ath_id <- shiny::reactive({
      ath <- athlete_name_r()
      if (is.null(ath) || !nzchar(ath) || is.null(athlete_id_df)) return(NA_character_)
      m <- athlete_id_df[tolower(trimws(athlete_id_df$name)) == tolower(trimws(ath)), , drop = FALSE]
      if (nrow(m) == 0) return(NA_character_)
      as.character(m$athlete_id[1])
    })

    output$comments_list <- shiny::renderUI({
      aid <- current_ath_id()
      all_c <- comments_rv()
      if (is.na(aid) || is.null(all_c) || nrow(all_c) == 0) {
        return(shiny::tags$p(style = "color:#7A869A; font-size:13px; margin:0;", "No comments recorded for this area yet."))
      }

      sec_c <- all_c[as.character(all_c$athlete_id) == aid & all_c$section == section, , drop = FALSE]
      if (nrow(sec_c) == 0) {
        return(shiny::tags$p(style = "color:#7A869A; font-size:13px; margin:0;", "No comments recorded for this area yet."))
      }

      items <- lapply(seq_len(nrow(sec_c)), function(i) {
        row <- sec_c[i, ]
        ts_lbl <- if (!is.na(row$created_at) && nzchar(row$created_at)) substr(as.character(row$created_at), 1, 16) else ""
        auth_lbl <- if (!is.na(row$author) && nzchar(trimws(row$author))) trimws(as.character(row$author)) else "Practitioner"
        shiny::div(
          style = "padding:10px 12px; margin-bottom:8px; background:#F8FAFC; border-left:3px solid #00B0F0; border-radius:4px;",
          shiny::div(
            style = "display:flex; justify-content:space-between; font-size:11px; color:#5B6478; margin-bottom:4px;",
            shiny::tags$strong(style = "color:#001550;", auth_lbl),
            shiny::tags$span(ts_lbl)
          ),
          shiny::div(
            style = "font-size:13px; color:#1E293B; white-space:pre-wrap;",
            as.character(row$comment)
          )
        )
      })
      shiny::div(style = "max-height:240px; overflow-y:auto;", items)
    })

    shiny::observeEvent(input$submit_comment, {
      aid <- current_ath_id()
      ath_name <- athlete_name_r()
      txt <- trimws(input$new_comment %||% "")

      if (is.na(aid)) {
        shiny::showNotification("Please select an athlete before submitting a comment.", type = "warning")
        return()
      }
      if (!nzchar(txt)) {
        shiny::showNotification("Please enter a comment before submitting.", type = "warning")
        return()
      }

      ok <- add_practitioner_comment(
        athlete_id   = aid,
        athlete_name = ath_name,
        section      = section,
        comment      = txt,
        author       = input$author_name %||% ""
      )

      if (isTRUE(ok)) {
        comments_rv(load_practitioner_comments())
        shiny::updateTextAreaInput(session, "new_comment", value = "")
        shiny::showNotification("Comment saved to database.", type = "message", duration = 3)
      } else {
        shiny::showNotification("Failed to save comment to database.", type = "error")
      }
    })

    shiny::observeEvent(input$delete_comments, {
      aid <- current_ath_id()
      if (is.na(aid)) {
        shiny::showNotification("Please select an athlete first.", type = "warning")
        return()
      }

      ok <- delete_practitioner_comments(athlete_id = aid, section = section)
      if (isTRUE(ok)) {
        comments_rv(load_practitioner_comments())
        shiny::updateTextAreaInput(session, "new_comment", value = "")
        shiny::showNotification("Previous comments deleted (now blank).", type = "message", duration = 3)
      } else {
        shiny::showNotification("Failed to delete comments.", type = "error")
      }
    })
  })
}
