### Biomechanics Profile Tab Helpers & Visualizations ###
# Extracted from Rowing Biomechanics Gateway (Biomechanics.DB)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(data.table)
  library(plotly)
  library(ggplot2)
  library(patchwork)
  library(stringr)
  library(htmltools)
})

# Path to SQLite database containing telemetry and discrete metrics
get_biomech_db_path <- function() {
  candidate_paths <- c(
    "C:/Rowing_Data/DB/Rowing_Biomechanics_Metrics.db",
    "../Shinny/Rowing_Biomechanics_Coach_Viewer/data/Rowing_Biomechanics_Metrics.db",
    "../Shinny/Biomechanics.DB/data/Rowing_Biomechanics_Metrics.db",
    "../../Rowing_Biomechanics/DB/Rowing_Biomechanics_Metrics.db",
    "./data/Rowing_Biomechanics_Metrics.db"
  )
  valid <- candidate_paths[file.exists(candidate_paths)]
  if (length(valid) > 0) normalizePath(valid[1], winslash = "/") else candidate_paths[1]
}

# 1. Load Biomechanics Metadata
load_biomech_metadata <- function(path_to_db = get_biomech_db_path()) {
  if (!file.exists(path_to_db)) return(data.frame())
  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), path_to_db, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
  if (is.null(con)) return(data.frame())
  on.exit(DBI::dbDisconnect(con))
  
  md <- tryCatch(DBI::dbGetQuery(con, "
    SELECT 
      m.SessionId,
      sa.AthleteName AS Name,
      sa.SeatPosition,
      sa.Side,
      m.Year,
      m.Month,
      m.Day,
      m.Date,
      m.Time AS StartTime,
      m.Location,
      m.BoatClass,
      m.AgeGroup,
      m.Event,
      m.PieceName,
      m.Comments,
      m.Duration,
      m.Distance,
      m.Rating,
      m.Pace,
      m.Rate_Bin AS 'Rate.Bin',
      m.Crew,
      m.Wind,
      m.Stream
    FROM session_meta m
    JOIN session_athletes sa ON m.SessionId = sa.SessionId
    ORDER BY m.Date DESC
  "), error = function(e) data.frame())
  if (nrow(md) > 0 && "Date" %in% names(md)) {
    md$Date <- as.Date(md$Date)
  }
  md
}

# 1b. Load Boat Class & Stroke Rate Benchmarks (discrete + recovery metrics)
load_biomech_benchmarks <- function(path_to_db = get_biomech_db_path()) {
  if (!file.exists(path_to_db)) return(data.frame())
  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), path_to_db, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
  if (is.null(con)) return(data.frame())
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tryCatch(DBI::dbGetQuery(con, "
    SELECT
      AgeGroup,
      BoatClass,
      Side,
      Metric,
      Rate_Bin AS 'Rate.Bin',
      Session_Count,
      Mean,
      SD
    FROM benchmarks_discrete
  "), error = function(e) data.frame())
}

# 2. Fetch Aperiodic Athlete Data
fetch_aperiodic_athlete_data <- function(sess_meta, athlete_name, path_to_db = get_biomech_db_path()) {
  if (is.null(sess_meta) || nrow(sess_meta) == 0) return(data.frame())
  sess_ids <- unique(sess_meta$SessionId)
  sess_ids <- sess_ids[nzchar(sess_ids) & !is.na(sess_ids)]
  if (length(sess_ids) == 0 || !file.exists(path_to_db)) return(data.frame())

  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), path_to_db, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
  if (is.null(con)) return(data.frame())
  on.exit(DBI::dbDisconnect(con))

  placeholders <- paste(rep("?", length(sess_ids)), collapse = ",")
  query <- sprintf("
    SELECT SessionId, SeatPosition, Side, SwivelPower,
           COALESCE(CatchAngle, MinAngle) AS CatchAngle,
           COALESCE(FinishAngle, MaxAngle) AS FinishAngle,
           COALESCE(MinAngle, CatchAngle) AS MinAngle,
           COALESCE(MaxAngle, FinishAngle) AS MaxAngle,
           CatchSlip, FinishSlip, AngleMaxF, Angle07F, Length, EffectiveLength
    FROM aperiodic_athlete_data
    WHERE SessionId IN (%s) AND AthleteName = ?
  ", placeholders)

  Data <- tryCatch(DBI::dbGetQuery(con, query, params = as.list(c(sess_ids, athlete_name))), error = function(e) data.frame())
  if (nrow(Data) == 0) return(data.frame())

  if (!"Length" %in% names(Data) || all(is.na(Data$Length))) {
    Data$Length <- abs(Data$CatchAngle) + Data$FinishAngle
  }
  if (!"EffectiveLength" %in% names(Data) || all(is.na(Data$EffectiveLength))) {
    Data$EffectiveLength <- Data$Length - coalesce(Data$CatchSlip, 0) - coalesce(Data$FinishSlip, 0)
  }
  Data$ArcEfficiency <- ifelse(!is.na(Data$Length) & Data$Length > 0,
                               (Data$EffectiveLength / Data$Length) * 100, NA_real_)

  Data <- Data %>% 
    mutate(Side = str_replace(Side, "Port", "Stroke"),
           Side = str_replace(Side, "Stbd", "Bow"))

  Data <- merge(sess_meta %>% dplyr::select(-any_of("Side")), Data, by = c("SessionId", "SeatPosition"))

  metric_cols <- c("SwivelPower", "CatchAngle", "FinishAngle", "MinAngle", "MaxAngle",
                   "CatchSlip", "FinishSlip", "AngleMaxF", "Angle07F", "Length",
                   "EffectiveLength", "ArcEfficiency")

  Data <- Data %>% 
    pivot_longer(cols = any_of(metric_cols),
                 names_to = "Metric",
                 values_to = "Value")
  return(Data)
}

# 3. Fetch Time Series (periodic_norm)
fetch_ts_raw <- function(sess_meta, athlete_name, path_to_db = get_biomech_db_path()) {
  if (is.null(sess_meta) || nrow(sess_meta) == 0 || !file.exists(path_to_db)) return(data.frame())
  sess_ids <- unique(sess_meta$SessionId)
  sess_ids <- sess_ids[nzchar(sess_ids) & !is.na(sess_ids)]
  if (length(sess_ids) == 0) return(data.frame())

  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), path_to_db, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
  if (is.null(con)) return(data.frame())
  on.exit(DBI::dbDisconnect(con))

  placeholders <- paste(rep("?", length(sess_ids)), collapse = ",")
  query <- sprintf("
    SELECT SessionId, SeatPosition, Side, NormalizedTime,
           GateAngle, GateForceX, GateForceY, GateAngleVel,
           Speed, Accel, RollAngle, PitchAngle, YawAngle
    FROM periodic_norm
    WHERE SessionId IN (%s) AND AthleteName = ?
  ", placeholders)

  df <- tryCatch(DBI::dbGetQuery(con, query, params = as.list(c(sess_ids, athlete_name))), error = function(e) data.frame())
  if (nrow(df) == 0) return(data.frame())

  sel_cols <- intersect(c("SessionId", "Date", "Event", "Location", "PieceName", "Crew", "Duration", "Distance", "Pace", "Rating", "Rate.Bin", "Comments"), names(sess_meta))
  unique_metadata <- sess_meta %>% 
    select(all_of(sel_cols)) %>% 
    distinct(SessionId, .keep_all = TRUE)

  df <- merge(df, unique_metadata, by = "SessionId")
  return(df)
}

# 4. Pace Parsing Helper
parse_pace_seconds <- function(pace_vec) {
  sapply(pace_vec, function(p) {
    if (is.null(p) || length(p) == 0 || is.na(p)) return(NA_real_)
    if (is.numeric(p)) return(as.numeric(p))
    s <- trimws(as.character(p))
    if (!nzchar(s)) return(NA_real_)
    if (grepl(":", s, fixed = TRUE)) {
      parts <- suppressWarnings(as.numeric(strsplit(s, ":", fixed = TRUE)[[1]]))
      if (length(parts) >= 2 && !any(is.na(parts[1:2]))) return(parts[1] * 60 + parts[2])
      return(NA_real_)
    }
    suppressWarnings(as.numeric(s))
  }, USE.NAMES = FALSE)
}

# 5. Calculate Recovery Metrics from Periodic Trace
calc_recovery_metrics_df <- function(p_df) {
  if (is.null(p_df) || nrow(p_df) == 0) return(data.frame())
  group_cols <- intersect(c("SessionId", "Side"), names(p_df))
  if (length(group_cols) == 0) group_cols <- "SessionId"
  
  res_list <- p_df %>%
    group_split(across(all_of(group_cols))) %>%
    lapply(function(sub) {
      if (nrow(sub) < 10) return(NULL)
      sess_id <- sub$SessionId[1]
      side <- if ("Side" %in% names(sub)) sub$Side[1] else "Stroke"
      
      avg_s <- mean(sub$Speed, na.rm = TRUE)
      if (is.na(avg_s)) return(NULL)
      
      if (avg_s < 1.5) {
        pace_sec <- if ("Pace" %in% names(sub)) parse_pace_seconds(sub$Pace[1]) else NA_real_
        v_mean <- if (!is.na(pace_sec) && pace_sec > 0) {
          500 / pace_sec
        } else 4.5
        v_curve <- v_mean + sub$Speed
      } else {
        v_curve <- sub$Speed
        v_mean <- avg_s
      }
      
      has_gate <- "GateAngle" %in% names(sub) && sum(!is.na(sub$GateAngle)) >= 5
      if (has_gate) {
        idx_catch <- which.min(sub$GateAngle)
        idx_finish <- which.max(sub$GateAngle)
      } else {
        idx_catch <- integer(0)
        idx_finish <- integer(0)
      }
      
      n_pts <- nrow(sub)
      if (length(idx_catch) > 0 && length(idx_finish) > 0 && idx_catch != idx_finish) {
        if (idx_catch < idx_finish) {
          drive_idx <- idx_catch:idx_finish
          rec_idx <- setdiff(1:n_pts, drive_idx)
        } else {
          drive_idx <- c(idx_catch:n_pts, 1:idx_finish)
          rec_idx <- setdiff(1:n_pts, drive_idx)
        }
      } else {
        if ("NormalizedTime" %in% names(sub)) {
          drive_idx <- which(sub$NormalizedTime >= 0 & sub$NormalizedTime <= 45)
          rec_idx <- setdiff(1:n_pts, drive_idx)
        } else {
          drive_idx <- 1:round(n_pts * 0.4)
          rec_idx <- (round(n_pts * 0.4) + 1):n_pts
        }
      }
      
      if (length(drive_idx) < 3 || length(rec_idx) < 3) return(NULL)
      
      v_drive <- mean(v_curve[drive_idx], na.rm = TRUE)
      v_rec <- mean(v_curve[rec_idx], na.rm = TRUE)
      if (is.na(v_drive) || is.na(v_rec) || v_drive <= 0) return(NULL)
      
      rsr <- v_rec / v_drive
      
      has_accel <- "Accel" %in% names(sub) && sum(!is.na(sub$Accel)) >= 5
      accel_rec_mean <- if (has_accel) mean(sub$Accel[rec_idx], na.rm = TRUE) else NA_real_
      accel_rec_max  <- if (has_accel) max(sub$Accel[rec_idx], na.rm = TRUE) else NA_real_
      accel_catch_min <- if (has_accel) min(sub$Accel, na.rm = TRUE) else NA_real_
      
      pct_drive_time <- length(drive_idx) / n_pts
      pct_rec_time <- 1 - pct_drive_time
      
      spm <- if ("Rating" %in% names(sub) && !is.na(sub$Rating[1]) && sub$Rating[1] > 0) sub$Rating[1] else 20
      t_stroke <- 60 / spm
      t_drive <- t_stroke * pct_drive_time
      t_rec <- t_stroke * pct_rec_time
      
      d_drive <- v_drive * t_drive
      d_rec <- v_rec * t_rec
      dps <- d_drive + d_rec
      pct_dps_rec <- (d_rec / dps) * 100
      
      v_min <- min(v_curve, na.rm = TRUE)
      v_max <- max(v_curve, na.rm = TRUE)
      v_retention <- if (v_max > 0) (v_min / v_max) * 100 else NA_real_
      
      data.frame(
        SessionId = sess_id,
        Side = side,
        Rating = spm,
        MeanSpeed = v_mean,
        DriveSpeed = v_drive,
        RecoverySpeed = v_rec,
        RecoverySpeedRatio = rsr,
        PctDPS_Recovery = pct_dps_rec,
        Dist_Recovery = d_rec,
        Dist_Drive = d_drive,
        DPS = dps,
        VelocityRetention = v_retention,
        MeanRecoveryAccel = accel_rec_mean,
        MaxRecoverySurge = accel_rec_max,
        CatchCheckAccel = accel_catch_min
      )
    })
  
  bind_rows(res_list)
}

# 6. Attach Recovery Metrics
attach_recovery_metrics <- function(ath_data, ts_data, sess_meta) {
  if (is.null(ts_data) || nrow(ts_data) == 0) return(ath_data)
  rec_metrics <- calc_recovery_metrics_df(ts_data)
  if (nrow(rec_metrics) == 0) return(ath_data)
  
  rec_metrics$HydroEfficiency <- NA_real_
  if (!is.null(ath_data) && nrow(ath_data) > 0 && "Metric" %in% names(ath_data)) {
    is_scull_meta <- !is.null(sess_meta) && "BoatClass" %in% names(sess_meta) &&
      any(grepl("x", sess_meta$BoatClass, ignore.case = TRUE), na.rm = TRUE)
    
    pow_by_sess <- ath_data %>%
      dplyr::filter(Metric == "SwivelPower", !is.na(Value), Value > 0) %>%
      group_by(SessionId, Side) %>%
      summarise(SidePow = mean(Value, na.rm = TRUE), .groups = "drop") %>%
      group_by(SessionId) %>%
      summarise(
        n_sides = n_distinct(Side),
        RowerPower = if (n_sides >= 2) sum(SidePow, na.rm = TRUE) else if (is_scull_meta) mean(SidePow, na.rm = TRUE) * 2 else mean(SidePow, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::select(SessionId, RowerPower)
    
    if (nrow(pow_by_sess) > 0) {
      rec_metrics <- rec_metrics %>%
        left_join(pow_by_sess, by = "SessionId") %>%
        mutate(HydroEfficiency = ifelse(!is.na(MeanSpeed) & MeanSpeed > 0 & !is.na(RowerPower) & RowerPower > 0,
                                        (MeanSpeed^3) / RowerPower, NA_real_)) %>%
        dplyr::select(-RowerPower)
    }
  }
  
  rec_long <- rec_metrics %>%
    pivot_longer(
      cols = any_of(c("RecoverySpeedRatio", "PctDPS_Recovery", "VelocityRetention",
                      "DPS", "CatchCheckAccel", "HydroEfficiency")),
      names_to = "Metric",
      values_to = "Value"
    ) %>%
    dplyr::filter(!is.na(Value)) %>%
    mutate(
      Side = str_replace(Side, "Port", "Stroke"),
      Side = str_replace(Side, "Stbd", "Bow")
    )
  
  if (!is.null(sess_meta) && nrow(sess_meta) > 0) {
    meta_sub <- sess_meta %>%
      distinct(SessionId, .keep_all = TRUE) %>%
      dplyr::select(any_of(c("SessionId", "SeatPosition", "Date", "Event", "Location", 
                             "PieceName", "Crew", "Duration", "Distance", "Pace", 
                             "Comments", "Rate.Bin")))
    rec_long <- inner_join(rec_long, meta_sub, by = "SessionId")
  }
  
  if (nrow(ath_data) > 0) {
    common_cols <- intersect(names(ath_data), names(rec_long))
    bind_rows(ath_data, rec_long %>% dplyr::select(all_of(common_cols)))
  } else {
    rec_long
  }
}

# 7. Extract Summary Metrics Comparison (Athlete vs Senior Benchmark)
extract_summary_metrics <- function(ath_df, bench_df, boat_class = "", raw_ts = NULL, rate_bins = NULL) {
  if (is.null(ath_df) || nrow(ath_df) == 0) return(NULL)
  
  get_ath <- function(m) {
    vals <- ath_df %>% dplyr::filter(Metric == m) %>% pull(Value)
    if (length(vals) == 0 || all(is.na(vals))) NA_real_ else mean(vals, na.rm = TRUE)
  }
  
  get_ath_side <- function(m, side_patterns) {
    if (!"Side" %in% names(ath_df)) return(NA_real_)
    vals <- ath_df %>% dplyr::filter(Metric == m, Side %in% side_patterns) %>% pull(Value)
    if (length(vals) == 0 || all(is.na(vals))) NA_real_ else mean(vals, na.rm = TRUE)
  }
  
  valid_rates <- if (!is.null(rate_bins)) rate_bins[nzchar(rate_bins) & !is.na(rate_bins) & rate_bins != "All Rates"] else character(0)
  
  get_b <- function(m) {
    if (is.null(bench_df) || nrow(bench_df) == 0) return(NA_real_)
    sub_m <- bench_df %>% dplyr::filter(Metric == m)
    if (nrow(sub_m) == 0) return(NA_real_)
    
    if (length(valid_rates) > 0 && "Rate.Bin" %in% names(sub_m)) {
      sub_r <- sub_m %>% dplyr::filter(Rate.Bin %in% valid_rates)
      if (nrow(sub_r) > 0) sub_m <- sub_r
    }
    
    vals <- sub_m %>% dplyr::filter(AgeGroup %in% c("SNR", "Senior")) %>% pull(Mean)
    if (length(vals) == 0 || all(is.na(vals))) {
      vals <- sub_m %>% dplyr::filter(AgeGroup %in% c("SNR", "Senior", "U23")) %>% pull(Mean)
    }
    if (length(vals) == 0 || all(is.na(vals))) {
      vals <- sub_m %>% dplyr::filter(AgeGroup %in% c("SNR", "Senior", "U23", "All")) %>% pull(Mean)
    }
    if (length(vals) == 0 || all(is.na(vals))) {
      vals <- sub_m %>% pull(Mean)
    }
    if (length(vals) == 0 || all(is.na(vals))) NA_real_ else mean(vals, na.rm = TRUE)
  }
  
  is_scull <- grepl("x", boat_class, ignore.case = TRUE)
  
  gate_pow_ath <- get_ath("SwivelPower")
  bow_pow_ath  <- get_ath_side("SwivelPower", c("Bow", "Stbd"))
  str_pow_ath  <- get_ath_side("SwivelPower", c("Stroke", "Port"))
  
  if (is_scull) {
    pow_ath <- if (!is.na(bow_pow_ath) && !is.na(str_pow_ath)) {
      bow_pow_ath + str_pow_ath
    } else if (!is.na(gate_pow_ath)) {
      gate_pow_ath * 2
    } else NA_real_
  } else {
    pow_ath <- gate_pow_ath
  }
  
  pow_b <- get_b("SwivelPower")
  if (is_scull && !is.na(pow_b) && pow_b > 0 && pow_b < 200) {
    pow_b <- pow_b * 2
  }
  if (is.na(pow_b) || pow_b <= 0) pow_b <- if (is_scull) 240 else 270
  
  len_ath <- get_ath("EffectiveLength")
  len_b   <- get_b("EffectiveLength")
  if (is.na(len_b) || len_b <= 0) len_b <- if (is_scull) 81 else 68
  
  slip_ath <- get_ath("CatchSlip")
  slip_b   <- get_b("CatchSlip")
  if (is.na(slip_b) || slip_b <= 0) slip_b <- 8.5
  
  fslip_ath <- get_ath("FinishSlip")
  fslip_b   <- get_b("FinishSlip")
  if (is.na(fslip_b) || fslip_b <= 0) fslip_b <- if (is_scull) 14.0 else 10.5
  
  cangle_ath <- get_ath("CatchAngle")
  cangle_b   <- get_b("CatchAngle")
  if (is.na(cangle_b)) cangle_b <- if (is_scull) -65 else -58
  
  fangle_ath <- get_ath("FinishAngle")
  fangle_b   <- get_b("FinishAngle")
  if (is.na(fangle_b)) fangle_b <- if (is_scull) 42 else 35
  
  tot_arc_ath <- if (!is.na(cangle_ath) && !is.na(fangle_ath)) abs(cangle_ath) + fangle_ath else NA_real_
  arc_eff_ath <- if (!is.na(len_ath) && !is.na(tot_arc_ath) && tot_arc_ath > 0) (len_ath / tot_arc_ath) * 100 else NA_real_
  
  f_timing_ath <- abs(get_ath("AngleMaxF"))
  f_timing_b   <- abs(get_b("AngleMaxF"))
  if (is.na(f_timing_b) || f_timing_b <= 0) f_timing_b <- 20.0
  
  rsr_ath <- get_ath("RecoverySpeedRatio")
  rsr_b   <- get_b("RecoverySpeedRatio")
  if (is.na(rsr_b) || rsr_b <= 0) rsr_b <- 1.18
  
  ret_ath <- get_ath("VelocityRetention")
  ret_b   <- get_b("VelocityRetention")
  if (is.na(ret_b) || ret_b <= 0) ret_b <- 58.0
  
  dps_rec_ath <- get_ath("PctDPS_Recovery")
  if (is.na(dps_rec_ath) || dps_rec_ath <= 0) dps_rec_ath <- 54.0
  
  v_mean_ath  <- NA_real_
  v_drive_ath <- NA_real_
  v_rec_ath   <- NA_real_
  catch_chk   <- NA_real_
  if (!is.null(raw_ts) && nrow(raw_ts) > 0) {
    rec_calc <- calc_recovery_metrics_df(raw_ts)
    if (nrow(rec_calc) > 0) {
      v_mean_ath  <- mean(rec_calc$MeanSpeed, na.rm = TRUE)
      v_drive_ath <- mean(rec_calc$DriveSpeed, na.rm = TRUE)
      v_rec_ath   <- mean(rec_calc$RecoverySpeed, na.rm = TRUE)
      catch_chk   <- mean(rec_calc$CatchCheckAccel, na.rm = TRUE)
    }
  }
  if (is.na(v_drive_ath) || v_drive_ath <= 0) {
    v_drive_ath <- 4.2
    v_rec_ath   <- v_drive_ath * (if (is.na(rsr_ath)) 1.16 else rsr_ath)
  }
  if (is.na(v_mean_ath) || v_mean_ath <= 0) {
    v_mean_ath <- mean(c(v_drive_ath, v_rec_ath), na.rm = TRUE)
  }
  
  hydro_eff_ath <- if (!is.na(v_mean_ath) && !is.na(pow_ath) && pow_ath > 0) (v_mean_ath^3) / pow_ath else NA_real_
  rate_context <- if (length(valid_rates) > 0) paste0(paste(valid_rates, collapse = ", "), " spm") else "All Rates"
  
  list(
    Athlete = list(
      SwivelPower = round(pow_ath, 1),
      BowPower = round(bow_pow_ath, 1),
      StrokePower = round(str_pow_ath, 1),
      EffectiveLength = round(len_ath, 1),
      ArcEfficiency = round(arc_eff_ath, 1),
      CatchSlip = round(slip_ath, 1),
      FinishSlip = round(fslip_ath, 1),
      CatchAngle = round(cangle_ath, 1),
      FinishAngle = round(fangle_ath, 1),
      AngleMaxF = round(f_timing_ath, 1),
      RecoverySpeedRatio = round(rsr_ath, 3),
      VelocityRetention = round(ret_ath, 1),
      PctDPS_Recovery = round(dps_rec_ath, 1),
      MeanSpeed = round(v_mean_ath, 2),
      DriveSpeed = round(v_drive_ath, 2),
      RecoverySpeed = round(v_rec_ath, 2),
      CatchCheckAccel = round(catch_chk, 1),
      HydroEff = round(hydro_eff_ath, 3)
    ),
    Benchmark = list(
      SwivelPower = round(pow_b, 1),
      EffectiveLength = round(len_b, 1),
      CatchSlip = round(slip_b, 1),
      FinishSlip = round(fslip_b, 1),
      CatchAngle = round(cangle_b, 1),
      FinishAngle = round(fangle_b, 1),
      AngleMaxF = round(f_timing_b, 1),
      RecoverySpeedRatio = round(rsr_b, 3),
      VelocityRetention = round(ret_b, 1)
    ),
    is_scull = is_scull,
    rate_context = rate_context
  )
}

# 8. Render Summary KPI Cards
render_summary_kpi_cards <- function(metrics_list) {
  if (is.null(metrics_list)) return(NULL)
  a <- metrics_list$Athlete
  b <- metrics_list$Benchmark
  is_scull <- isTRUE(metrics_list$is_scull)
  
  diff_pct <- function(val, bench) {
    if (is.na(val) || is.na(bench) || bench <= 0) return("")
    d <- round(((val - bench) / bench) * 100, 1)
    if (d >= 0) paste0("+", d, "% vs SNR") else paste0(d, "% vs SNR")
  }
  
  diff_deg <- function(val, bench) {
    if (is.na(val) || is.na(bench)) return("")
    d <- round(val - bench, 1)
    if (d >= 0) paste0("+", d, "° vs SNR") else paste0(d, "° vs SNR")
  }
  
  pow_badge_color <- if (is.na(a$SwivelPower) || is.na(b$SwivelPower)) "info" else if (a$SwivelPower >= b$SwivelPower) "success" else "warning"
  len_badge_color <- if (is.na(a$EffectiveLength) || is.na(b$EffectiveLength)) "info" else if (a$EffectiveLength >= b$EffectiveLength) "success" else "warning"
  slip_badge_color <- if (is.na(a$CatchSlip) || is.na(b$CatchSlip)) "info" else if (a$CatchSlip <= b$CatchSlip) "success" else "warning"
  rsr_badge_color <- if (is.na(a$RecoverySpeedRatio) || is.na(b$RecoverySpeedRatio)) "info" else if (a$RecoverySpeedRatio >= b$RecoverySpeedRatio) "success" else "warning"
  ret_badge_color <- if (is.na(a$VelocityRetention) || is.na(b$VelocityRetention)) "info" else if (a$VelocityRetention >= b$VelocityRetention) "success" else "warning"
  
  card_item <- function(title, value, unit, subtitle, badge_text, badge_color = "success", border_color = "#2E7D32") {
    badge_bg <- switch(badge_color,
      "success" = "#E8F5E9",
      "warning" = "#FFF3E0",
      "info"    = "#E3F2FD",
      "danger"  = "#FFEBEE",
      "#ECEFF1"
    )
    badge_fg <- switch(badge_color,
      "success" = "#2E7D32",
      "warning" = "#E65100",
      "info"    = "#1565C0",
      "danger"  = "#C62828",
      "#455A64"
    )
    
    tags$div(
      style = sprintf("
        background: white;
        border-radius: 8px;
        padding: 10px 12px;
        border: 1px solid #E0E0E0;
        border-left: 5px solid %s;
        box-shadow: 0 1px 4px rgba(0,0,0,0.06);
        flex: 1 1 135px;
        min-width: 130px;
      ", border_color),
      tags$div(
        style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 2px; gap: 4px;",
        tags$span(style = "font-size: 10.5px; font-weight: 700; text-transform: uppercase; color: #616161; letter-spacing: 0.3px;", title),
        if (nzchar(badge_text)) {
          tags$span(style = sprintf("font-size: 9.5px; font-weight: 700; background: %s; color: %s; padding: 1px 5px; border-radius: 10px; white-space: nowrap;", badge_bg, badge_fg), badge_text)
        } else NULL
      ),
      tags$div(
        style = "display: flex; align-items: baseline; gap: 4px;",
        tags$span(style = "font-size: 20px; font-weight: 800; color: #212121;", ifelse(is.na(value), "--", as.character(value))),
        tags$span(style = "font-size: 11.5px; font-weight: 600; color: #757575;", unit)
      ),
      tags$div(style = "font-size: 10px; color: #757575; margin-top: 1px;", subtitle)
    )
  }
  
  tot_arc <- abs(a$CatchAngle) + a$FinishAngle
  pow_sub <- if (is_scull && !is.na(a$BowPower) && !is.na(a$StrokePower)) {
    sprintf("Bow: %.0f | Str: %.0f W (SNR: %.0f)", a$BowPower, a$StrokePower, b$SwivelPower)
  } else {
    sprintf("Senior Std: %.0f W", b$SwivelPower)
  }
  len_sub <- if (!is.na(a$ArcEfficiency)) {
    sprintf("Arc Eff: %.0f%% (Tot: %.1f°)", a$ArcEfficiency, tot_arc)
  } else {
    sprintf("Total Arc: %.1f°", tot_arc)
  }
  hydro_sub <- if (!is.na(a$CatchCheckAccel)) {
    sprintf("%.2f m/s | Check: %.1f m/s²", a$MeanSpeed, a$CatchCheckAccel)
  } else {
    sprintf("Mean Speed: %.2f m/s", a$MeanSpeed)
  }
  
  tags$div(
    style = "display: flex; flex-direction: row; gap: 8px; margin-bottom: 10px; flex-wrap: wrap;",
    card_item(if (is_scull) "Rower Power" else "Swivel Power", a$SwivelPower, "W", pow_sub, diff_pct(a$SwivelPower, b$SwivelPower), pow_badge_color, "#1565C0"),
    card_item("Effective Length", a$EffectiveLength, "deg", len_sub, diff_deg(a$EffectiveLength, b$EffectiveLength), len_badge_color, "#2E7D32"),
    card_item("Catch Slip", a$CatchSlip, "deg", sprintf("Senior Std: %.1f°", b$CatchSlip), diff_deg(a$CatchSlip, b$CatchSlip), slip_badge_color, "#00897B"),
    card_item("Force Timing", sprintf("%.1f", -abs(a$AngleMaxF)), "deg", "Peak Force Position", sprintf("SNR: -%.1f°", abs(b$AngleMaxF)), "info", "#8E24AA"),
    card_item("Boat Run (RSR)", a$RecoverySpeedRatio, "", sprintf("Glide: %.1f%% DPS", a$PctDPS_Recovery), diff_pct(a$RecoverySpeedRatio, b$RecoverySpeedRatio), rsr_badge_color, "#43A047"),
    card_item("Velocity Retention", a$VelocityRetention, "%", sprintf("SNR Std: %.1f%%", b$VelocityRetention), diff_pct(a$VelocityRetention, b$VelocityRetention), ret_badge_color, "#FB8C00"),
    card_item("Hydro Efficiency", a$HydroEff, "v³/W", hydro_sub, if (!is.na(a$MeanSpeed)) sprintf("%.2f m/s", a$MeanSpeed) else "", "info", "#0D3B66")
  )
}

# 9. Render Archetype Banner
render_archetype_banner <- function(metrics_list) {
  if (is.null(metrics_list)) return(NULL)
  a <- metrics_list$Athlete
  b <- metrics_list$Benchmark
  
  pct_safe <- function(val, bench) {
    if (is.na(val) || is.na(bench) || bench <= 0) return(NA_real_)
    (val / bench) * 100
  }
  
  drive_parts <- c(pct_safe(a$SwivelPower, b$SwivelPower), pct_safe(a$EffectiveLength, b$EffectiveLength))
  run_parts   <- c(pct_safe(a$VelocityRetention, b$VelocityRetention), pct_safe(a$RecoverySpeedRatio, b$RecoverySpeedRatio))
  
  drive_idx <- if (all(is.na(drive_parts))) 100 else round(mean(drive_parts, na.rm = TRUE), 1)
  run_idx   <- if (all(is.na(run_parts))) 100 else round(mean(run_parts, na.rm = TRUE), 1)
  
  if (drive_idx >= 98 && run_idx >= 98) {
    arch_title <- "Elite Complete Profile (High Drive + High Boat Run)"
    arch_msg   <- "Strong mechanical drive output paired with efficient hull glide and catch retention. Focus on preserving Velocity Retention while scaling race stroke rate."
    bg <- "#F1F8E9"; bdr <- "#2E7D32"; fg <- "#1B5E20"
  } else if (drive_idx < 98 && run_idx >= 98) {
    arch_title <- "Run-Efficient / Technical Profile (High Speed per Watt)"
    arch_msg   <- "Strong hull run and catch speed preservation relative to wattage. High performance ceiling: preserving boat feel while building +15–25 W of drive power unlocks major speed."
    bg <- "#E0F2F1"; bdr <- "#00796B"; fg <- "#004D40"
  } else if (drive_idx >= 98 && run_idx < 98) {
    arch_title <- "Drive-Dominant / Catch-Check Limited (Free Speed Available)"
    arch_msg   <- "Strong drive power/arc partially offset by catch check or recovery loss. Smoothing deceleration in the final 20% of the slide and sharpening catch lock-on yields immediate free speed."
    bg <- "#FFF3E0"; bdr <- "#E65100"; fg <- "#BF360C"
  } else {
    arch_title <- "Developing Complete Cycle (Build Arc & Connection First)"
    arch_msg   <- "Prioritize effective propulsion arc and crisp front-end catch connection at controlled rates before loading peak race wattage."
    bg <- "#ECEFF1"; bdr <- "#546E7A"; fg <- "#263238"
  }
  
  rate_lbl <- if (!is.null(metrics_list$rate_context)) metrics_list$rate_context else "All Rates"
  
  tags$div(
    style = sprintf("
      background: %s;
      border: 1px solid #CFD8DC;
      border-left: 5px solid %s;
      border-radius: 6px;
      padding: 8px 14px;
      margin-bottom: 12px;
      display: flex;
      justify-content: space-between;
      align-items: center;
      flex-wrap: wrap;
      gap: 10px;
    ", bg, bdr),
    tags$div(
      style = "flex: 1 1 420px;",
      tags$div(style = sprintf("font-weight: 800; font-size: 12.5px; color: %s; margin-bottom: 2px;", fg), arch_title),
      tags$div(style = "font-size: 11.5px; color: #37474F; line-height: 1.35;", arch_msg)
    ),
    tags$div(
      style = "display: flex; align-items: center; gap: 8px; flex-wrap: wrap;",
      tags$span(style = "background: white; border: 1px solid #CFD8DC; border-radius: 4px; padding: 3px 8px; font-size: 11px; font-weight: 700; color: #0D3B66;",
                sprintf("Drive Index: %.0f%%", drive_idx)),
      tags$span(style = "background: white; border: 1px solid #CFD8DC; border-radius: 4px; padding: 3px 8px; font-size: 11px; font-weight: 700; color: #00796B;",
                sprintf("Run Index: %.0f%%", run_idx)),
      tags$span(style = "font-size: 10.5px; color: #546E7A; font-style: italic;",
                sprintf("SNR Bench: %s", rate_lbl))
    )
  )
}

# 10. Capability Radar (Plotly)
build_capability_radar <- function(ath_metrics, bench_metrics, athlete_name = "Athlete", rate_metrics_list = NULL) {
  clean_categories <- c(
    "Power Output",
    "Effective Length",
    "Catch Connection",
    "Force Timing",
    "Boat Run (RSR)",
    "Velocity Retention"
  )
  
  display_categories <- c(
    "Power<br>Output",
    "Effective<br>Length",
    "Catch<br>Connection",
    "Force<br>Timing",
    "Boat Run<br>(RSR)",
    "Velocity<br>Retention"
  )
  cats_closed <- c(display_categories, display_categories[1])
  
  bench_scores <- rep(100, length(display_categories))
  bench_scores <- c(bench_scores, bench_scores[1])
  hover_text_bench <- paste0("<b>Senior Benchmark</b>: 100% Standard<br>", clean_categories)
  hover_text_bench <- c(hover_text_bench, hover_text_bench[1])
  
  p <- plot_ly(type = 'scatterpolar', mode = 'lines+markers') %>%
    add_trace(
      r = bench_scores,
      theta = cats_closed,
      name = "Senior Benchmark (100%)",
      line = list(color = "#D4AF37", dash = "dash", width = 2),
      marker = list(color = "#D4AF37", size = 4),
      fill = "none",
      hoverinfo = "text",
      text = hover_text_bench
    )
  
  calc_scores <- function(a, b) {
    p_ath <- a$SwivelPower; p_b <- b$SwivelPower
    score_power <- if (is.na(p_ath) || is.na(p_b) || p_b <= 0) 100 else round((p_ath / p_b) * 100, 1)
    
    l_ath <- a$EffectiveLength; l_b <- b$EffectiveLength
    score_len <- if (is.na(l_ath) || is.na(l_b) || l_b <= 0) 100 else round((l_ath / l_b) * 100, 1)
    
    s_ath <- a$CatchSlip; s_b <- b$CatchSlip
    score_conn <- if (is.na(s_ath) || is.na(s_b) || s_b <= 0) 100 else round((1 + (s_b - s_ath) / s_b) * 100, 1)
    score_conn <- max(50, min(150, score_conn))
    
    f_ath <- abs(a$AngleMaxF); f_b <- abs(b$AngleMaxF)
    score_timing <- if (is.na(f_ath) || is.na(f_b) || f_b <= 0) 100 else round((f_ath / f_b) * 100, 1)
    
    r_ath <- a$RecoverySpeedRatio; r_b <- b$RecoverySpeedRatio
    score_run <- if (is.na(r_ath) || is.na(r_b) || r_b <= 0) 100 else round((r_ath / r_b) * 100, 1)
    
    v_ath <- a$VelocityRetention; v_b <- b$VelocityRetention
    score_ret <- if (is.na(v_ath) || is.na(v_b) || v_b <= 0) 100 else round((v_ath / v_b) * 100, 1)
    
    ath_scores <- c(score_power, score_len, score_conn, score_timing, score_run, score_ret)
    c(ath_scores, ath_scores[1])
  }
  
  calc_hover <- function(lbl, a, b, scores) {
    p_ath <- a$SwivelPower; p_b <- b$SwivelPower
    l_ath <- a$EffectiveLength; l_b <- b$EffectiveLength
    s_ath <- a$CatchSlip; s_b <- b$CatchSlip
    f_ath <- abs(a$AngleMaxF); f_b <- abs(b$AngleMaxF)
    r_ath <- a$RecoverySpeedRatio; r_b <- b$RecoverySpeedRatio
    v_ath <- a$VelocityRetention; v_b <- b$VelocityRetention
    
    ht <- sprintf(
      "<b>%s</b><br>%s: %.1f%%<br>Actual: %.1f<br>Senior Bench: %.1f",
      lbl, clean_categories, scores[1:6],
      c(p_ath, l_ath, s_ath, f_ath, r_ath, v_ath),
      c(p_b, l_b, s_b, f_b, r_b, v_b)
    )
    c(ht, ht[1])
  }
  
  rate_colors <- c(
    "<20"   = "#1976D2",
    "20"    = "#0288D1",
    "20-24" = "#00897B",
    "24-28" = "#00796B",
    "28-32" = "#FB8C00",
    "32-36" = "#2E7D32",
    "36-40" = "#D81B60",
    ">40"   = "#8E24AA"
  )
  
  if (!is.null(rate_metrics_list) && length(rate_metrics_list) > 1) {
    for (r_name in names(rate_metrics_list)) {
      sm_r <- rate_metrics_list[[r_name]]
      a_r <- sm_r$Athlete
      b_r <- if (!is.null(sm_r$Benchmark)) sm_r$Benchmark else bench_metrics
      scores_r <- calc_scores(a_r, b_r)
      hover_r <- calc_hover(paste0(athlete_name, " (Rate ", r_name, ")"), a_r, b_r, scores_r)
      col_r <- if (r_name %in% names(rate_colors)) rate_colors[[r_name]] else "#455A64"
      is_race <- r_name %in% c("32-36", "36-40")
      
      p <- p %>% add_trace(
        r = scores_r,
        theta = cats_closed,
        name = paste0("Rate ", r_name),
        mode = "lines+markers",
        line = list(color = col_r, width = if (is_race) 2.6 else 1.8),
        marker = list(color = col_r, size = if (is_race) 6 else 4),
        hoverinfo = "text",
        text = hover_r
      )
    }
  } else {
    scores <- calc_scores(ath_metrics, bench_metrics)
    hover <- calc_hover(athlete_name, ath_metrics, bench_metrics, scores)
    p <- p %>% add_trace(
      r = scores,
      theta = cats_closed,
      name = athlete_name,
      fill = 'toself',
      fillcolor = 'rgba(46, 125, 50, 0.30)',
      line = list(color = '#2E7D32', width = 2.5),
      marker = list(color = '#2E7D32', size = 7),
      hoverinfo = "text",
      text = hover
    )
  }
  
  p %>% layout(
    polar = list(
      domain = list(x = c(0.08, 0.92), y = c(0.04, 0.96)),
      radialaxis = list(
        visible = TRUE,
        range = c(50, 130),
        tickvals = c(60, 80, 100, 120),
        ticktext = c("60%", "80%", "100%", "120%"),
        angle = 45,
        color = "grey40"
      ),
      angularaxis = list(
        tickfont = list(size = 9.5, face = "bold", color = "#263238"),
        rotation = 90,
        direction = "clockwise"
      )
    ),
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15, font = list(size = 10)),
    margin = list(t = 25, b = 25, l = 45, r = 45)
  )
}

# 11. Core Capabilities & Stroke Profile Panels (ggplot + patchwork)
render_summary_panels <- function(metrics_list) {
  if (is.null(metrics_list)) return(NULL)
  ath_metrics <- metrics_list$Athlete
  bench_metrics <- metrics_list$Benchmark
  is_scull <- metrics_list$is_scull
  
  df_bars <- data.frame(
    MetricName = c("Swivel Power", "Effective Length", "Catch Connection", 
                   "Peak Force Timing", "Recovery Run (RSR)", "Velocity Retention"),
    Athlete = c(ath_metrics$SwivelPower, ath_metrics$EffectiveLength, ath_metrics$CatchSlip, 
                abs(ath_metrics$AngleMaxF), ath_metrics$RecoverySpeedRatio, ath_metrics$VelocityRetention),
    SeniorBench = c(bench_metrics$SwivelPower, bench_metrics$EffectiveLength, bench_metrics$CatchSlip, 
                    abs(bench_metrics$AngleMaxF), bench_metrics$RecoverySpeedRatio, bench_metrics$VelocityRetention),
    Unit = c("W", "°", "°", "°", "", "%")
  )
  
  df_bars$PctBenchmark <- c(
    round((ath_metrics$SwivelPower / bench_metrics$SwivelPower) * 100, 1),
    round((ath_metrics$EffectiveLength / bench_metrics$EffectiveLength) * 100, 1),
    round((1 + (bench_metrics$CatchSlip - ath_metrics$CatchSlip) / bench_metrics$CatchSlip) * 100, 1),
    round((abs(ath_metrics$AngleMaxF) / abs(bench_metrics$AngleMaxF)) * 100, 1),
    round((ath_metrics$RecoverySpeedRatio / bench_metrics$RecoverySpeedRatio) * 100, 1),
    round((ath_metrics$VelocityRetention / bench_metrics$VelocityRetention) * 100, 1)
  )
  df_bars$IsBetter <- df_bars$PctBenchmark >= 100
  df_bars$MetricName <- factor(df_bars$MetricName, levels = rev(df_bars$MetricName))
  
  p1 <- ggplot(df_bars, aes(x = MetricName, y = PctBenchmark, fill = IsBetter)) +
    geom_col(width = 0.55, color = "grey30", linewidth = 0.5) +
    geom_hline(yintercept = 100, linetype = "dashed", color = "#D4AF37", linewidth = 1.1) +
    geom_text(aes(label = sprintf("%.1f%s (%.0f%%)", Athlete, Unit, PctBenchmark)), 
              hjust = ifelse(df_bars$PctBenchmark > 100, 1.05, -0.05), 
              fontface = "bold", size = 3.0, color = ifelse(df_bars$PctBenchmark > 100, "white", "black")) +
    coord_flip(ylim = c(40, 140)) +
    scale_fill_manual(values = c("TRUE" = "#2E7D32", "FALSE" = "#E57373")) +
    labs(
      title = "Core Capabilities vs Senior Standard (% of Benchmark)",
      subtitle = "Dashed line indicates Senior Standard (100%)",
      x = "", y = "% Standard"
    ) +
    theme_minimal() +
    theme(
      legend.position = "none",
      plot.title = element_text(size = 9.5, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 8, hjust = 0.5, color = "#B7950B", face = "bold", margin = margin(b = 2)),
      axis.text.y = element_text(size = 8.5, face = "bold", color = "black"),
      axis.text.x = element_text(size = 8, color = "black"),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = "#FAFAFA", color = "grey85"),
      plot.margin = margin(t = 2, r = 8, b = 2, l = 4)
    )
  
  c_entry <- ath_metrics$CatchAngle
  c_grip  <- ath_metrics$CatchAngle + ath_metrics$CatchSlip
  f_start_slip <- ath_metrics$FinishAngle - ath_metrics$FinishSlip
  f_exit  <- ath_metrics$FinishAngle
  
  df_arc <- data.frame(
    Segment = factor(c("Catch Slip", "Effective Drive", "Finish Slip"),
                     levels = c("Catch Slip", "Effective Drive", "Finish Slip")),
    xmin = c(c_entry, c_grip, f_start_slip),
    xmax = c(c_grip, f_start_slip, f_exit),
    ymin = c(0.4, 0.4, 0.4),
    ymax = c(1.4, 1.4, 1.4)
  )
  
  tot_arc <- abs(ath_metrics$CatchAngle) + ath_metrics$FinishAngle
  arc_eff_pct <- if (!is.null(ath_metrics$ArcEfficiency) && !is.na(ath_metrics$ArcEfficiency)) {
    ath_metrics$ArcEfficiency
  } else if (!is.na(tot_arc) && tot_arc > 0) {
    round((ath_metrics$EffectiveLength / tot_arc) * 100, 0)
  } else NA_real_
  
  eff_arc_lbl <- if (!is.na(arc_eff_pct)) {
    sprintf("Effective Arc: %.1f° (%.0f%%)", ath_metrics$EffectiveLength, arc_eff_pct)
  } else {
    sprintf("Effective Arc: %.1f°", ath_metrics$EffectiveLength)
  }
  
  df_labels <- data.frame(
    x = c((c_entry + c_grip) / 2, (c_grip + f_start_slip) / 2, (f_start_slip + f_exit) / 2),
    y = c(1.70, 0.90, 1.70),
    label = c(sprintf("Catch\n%.1f°", ath_metrics$CatchSlip),
              eff_arc_lbl,
              sprintf("Finish\n%.1f°", ath_metrics$FinishSlip)),
    color = c("#C62828", "white", "#E65100"),
    size = c(2.6, 2.8, 2.6)
  )
  
  x_min_round <- if (is_scull) -80 else -70
  x_max_round <- if (is_scull) 60 else 45
  x_breaks <- seq(x_min_round + (if (is_scull) 0 else 10), x_max_round, by = 20)
  
  p2 <- ggplot() +
    geom_rect(data = df_arc, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = Segment), 
              color = "grey25", linewidth = 0.5) +
    geom_text(data = df_labels, aes(x = x, y = y, label = label), 
              fontface = "bold", size = df_labels$size, color = df_labels$color, lineheight = 0.85) +
    scale_fill_manual(values = c("Catch Slip" = "#D32F2F", 
                                 "Effective Drive" = "#2E7D32", 
                                 "Finish Slip" = "#F57C00")) +
    scale_x_continuous(breaks = x_breaks) +
    coord_cartesian(xlim = c(x_min_round + 2, x_max_round + 2), ylim = c(0.05, 2.05)) +
    labs(title = sprintf("Blade Arc (Total: %.1f°)", tot_arc),
         x = "Gate Angle (°)") +
    theme_minimal() +
    theme(
      legend.position = "top",
      legend.title = element_blank(),
      legend.text = element_text(size = 7.5, face = "bold"),
      legend.key.size = unit(0.32, "cm"),
      legend.margin = margin(b = -4, t = 0),
      axis.title.y = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      axis.text.x = element_text(size = 8, color = "black"),
      axis.title.x = element_text(size = 8.5),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(size = 9.5, face = "bold", hjust = 0.5),
      panel.background = element_rect(fill = "#FAFAFA", color = "grey85"),
      plot.margin = margin(t = 2, r = 6, b = 2, l = 4)
    )
  
  df_run <- data.frame(
    Phase = factor(c("Drive", "Recovery"), levels = c("Drive", "Recovery")),
    Speed = c(ath_metrics$DriveSpeed, ath_metrics$RecoverySpeed),
    label = c(sprintf("%.2f m/s\n(%.0f%% DPS)", ath_metrics$DriveSpeed, 100 - ath_metrics$PctDPS_Recovery),
              sprintf("%.2f m/s\n(%.0f%% DPS)", ath_metrics$RecoverySpeed, ath_metrics$PctDPS_Recovery))
  )
  
  p3 <- ggplot(df_run, aes(x = Phase, y = Speed, fill = Phase)) +
    geom_col(width = 0.48, color = "grey30", linewidth = 0.5) +
    geom_text(aes(label = label), vjust = 1.25, fontface = "bold", size = 2.7, color = "white", lineheight = 0.9) +
    scale_fill_manual(values = c("Drive" = "#1565C0", "Recovery" = "#2E7D32")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(
      title = "Boat Run Dynamics",
      subtitle = sprintf("RSR: %.3f  |  Retention: %.1f%%", ath_metrics$RecoverySpeedRatio, ath_metrics$VelocityRetention),
      x = "", y = "m/s"
    ) +
    theme_minimal() +
    theme(
      legend.position = "none",
      plot.title = element_text(size = 9.5, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 8, face = "bold", hjust = 0.5, color = "#263238", margin = margin(b = 2)),
      axis.text.x = element_text(size = 8, face = "bold", color = "black"),
      axis.text.y = element_text(size = 7.5, color = "black"),
      axis.title.y = element_text(size = 8),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = "#FAFAFA", color = "grey85"),
      plot.margin = margin(t = 2, r = 6, b = 2, l = 4)
    )
  
  p1 / (p2 | p3) + plot_layout(heights = c(1.3, 1))
}

# 12. Fetch Boat Class Efficiency Peers
fetch_boatclass_efficiency_peers <- function(boat_class, rate_bins = NULL, only_2km = FALSE, target_db = get_biomech_db_path()) {
  if (is.null(boat_class) || !nzchar(boat_class) || !file.exists(target_db)) return(data.frame())
  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), target_db, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
  if (is.null(con)) return(data.frame())
  on.exit(DBI::dbDisconnect(con))
  
  meta <- tryCatch(DBI::dbGetQuery(con, "
    SELECT SessionId, Date, BoatClass, PieceName, Crew, Distance, Rating, Pace, Rate_Bin
    FROM session_meta
  "), error = function(e) data.frame())
  if (nrow(meta) == 0) return(data.frame())
  
  meta <- meta %>% dplyr::filter(BoatClass == boat_class)
  if (nrow(meta) == 0) return(data.frame())
  
  valid_rates <- if (!is.null(rate_bins)) rate_bins[nzchar(rate_bins) & !is.na(rate_bins) & rate_bins != "All Rates"] else character(0)
  if (length(valid_rates) > 0) {
    meta <- meta %>% dplyr::filter(Rate_Bin %in% valid_rates)
  }
  
  if (isTRUE(only_2km)) {
    dist_num <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(meta$Distance))))
    rate_num <- suppressWarnings(as.numeric(meta$Rating))
    meta <- meta[!is.na(dist_num) & dist_num >= 1750 & dist_num <= 2250 &
                 !is.na(rate_num) & rate_num >= 28, , drop = FALSE]
  }
  if (nrow(meta) == 0) return(data.frame())
  
  sess_ids <- unique(meta$SessionId)
  placeholders <- paste(rep("?", length(sess_ids)), collapse = ",")
  is_scull <- grepl("x", boat_class, ignore.case = TRUE)
  
  pow_df <- tryCatch(DBI::dbGetQuery(con, sprintf("
    SELECT SessionId, SeatPosition, Side, AVG(SwivelPower) AS GatePower
    FROM aperiodic_athlete_data
    WHERE SessionId IN (%s) AND SwivelPower IS NOT NULL AND SwivelPower > 0
    GROUP BY SessionId, SeatPosition, Side
  ", placeholders), params = as.list(sess_ids)), error = function(e) data.frame())
  if (nrow(pow_df) == 0) return(data.frame())
  
  sess_pow <- pow_df %>%
    group_by(SessionId, SeatPosition) %>%
    summarise(
      n_sides = n_distinct(Side),
      SeatPower = if (is_scull) {
        if (n_sides >= 2) sum(GatePower, na.rm = TRUE) else mean(GatePower, na.rm = TRUE) * 2
      } else {
        mean(GatePower, na.rm = TRUE)
      },
      .groups = "drop"
    ) %>%
    group_by(SessionId) %>%
    summarise(RowerPower = mean(SeatPower, na.rm = TRUE), .groups = "drop")
  
  spd_df <- tryCatch(DBI::dbGetQuery(con, sprintf("
    SELECT SessionId, MIN(Speed) AS min_s, MAX(Speed) AS max_s, AVG(Speed) AS avg_s, COUNT(Speed) AS n_s
    FROM periodic_norm
    WHERE SessionId IN (%s) AND Speed IS NOT NULL
    GROUP BY SessionId
    HAVING COUNT(Speed) >= 10
  ", placeholders), params = as.list(sess_ids)), error = function(e) data.frame())
  if (nrow(spd_df) == 0) return(data.frame())
  
  peers <- meta %>%
    distinct(SessionId, .keep_all = TRUE) %>%
    inner_join(sess_pow, by = "SessionId") %>%
    inner_join(spd_df, by = "SessionId") %>%
    mutate(
      PaceSec = parse_pace_seconds(Pace),
      Speed = ifelse(avg_s < 1.5,
                     ifelse(!is.na(PaceSec) & PaceSec > 60 & PaceSec < 300, 500 / PaceSec, NA_real_),
                     avg_s),
      v_min = ifelse(avg_s < 1.5, Speed + min_s, min_s),
      v_max = ifelse(avg_s < 1.5, Speed + max_s, max_s),
      VelRet = ifelse(!is.na(v_max) & v_max > 0, (v_min / v_max) * 100, NA_real_),
      HydroEff = ifelse(!is.na(Speed) & !is.na(RowerPower) & RowerPower > 0, (Speed^3) / RowerPower, NA_real_),
      RatingNum = suppressWarnings(as.numeric(Rating))
    ) %>%
    dplyr::filter(
      !is.na(Speed), Speed >= 2.5, Speed <= 6.8,
      !is.na(RowerPower), RowerPower >= 80, RowerPower <= 650,
      !is.na(VelRet), VelRet >= 35, VelRet <= 95
    )
  
  peers
}

# 13. Build Efficiency Map (Plotly)
build_efficiency_map_plotly <- function(peers, sel_session_ids = character(0), athlete_name = "Athlete", boat_class = "", rates_sel = NULL, only_2km = FALSE) {
  if (is.null(peers) || nrow(peers) == 0) {
    return(plot_ly() %>% layout(title = list(text = "No Boat-Class peer sessions match the current filters.")))
  }
  
  peers <- peers %>%
    mutate(
      IsSelected = SessionId %in% sel_session_ids,
      PieceDisp = ifelse(!is.na(PieceName) & nzchar(PieceName), PieceName, SessionId),
      CrewDisp = ifelse(!is.na(Crew) & nzchar(Crew), Crew, "NSWIS Crew"),
      PaceDisp = ifelse(!is.na(Pace) & nzchar(as.character(Pace)), as.character(Pace),
                        sprintf("%d:%04.1f", floor(PaceSec / 60), PaceSec %% 60)),
      HoverText = sprintf(
        "<b>%s</b><br>%s (%s)<br>Rate: %.1f spm | Pace: %s<br>Rower Power: %.0f W<br>Boat Speed: %.2f m/s<br>Vel. Retention: %.1f%%<br>Hydro Eff: %.3f v³/W",
        CrewDisp, PieceDisp, as.character(Date),
        ifelse(is.na(RatingNum), 0, RatingNum), PaceDisp,
        RowerPower, Speed, VelRet, HydroEff
      )
    )
  
  peer_other <- peers %>% dplyr::filter(!IsSelected)
  peer_sel   <- peers %>% dplyr::filter(IsSelected)
  
  p <- plot_ly()
  
  if (nrow(peer_other) > 0) {
    p <- p %>% add_trace(
      data = peer_other,
      x = ~RowerPower,
      y = ~Speed,
      type = "scatter",
      mode = "markers",
      name = paste0(boat_class, " Peers (n=", nrow(peer_other), ")"),
      text = ~HoverText,
      hoverinfo = "text",
      marker = list(
        size = 8.5,
        opacity = 0.72,
        color = ~VelRet,
        colorscale = "Viridis",
        showscale = TRUE,
        colorbar = list(title = list(text = "Vel. Ret.<br>(%)", font = list(size = 10)),
                        thickness = 14, len = 0.75),
        line = list(color = "rgba(255,255,255,0.5)", width = 0.7)
      )
    )
  }
  
  if (nrow(peers) >= 4 && sd(peers$RowerPower, na.rm = TRUE) > 1) {
    fit <- tryCatch(lm(Speed ~ RowerPower, data = peers), error = function(e) NULL)
    if (!is.null(fit)) {
      x_seq <- seq(min(peers$RowerPower, na.rm = TRUE), max(peers$RowerPower, na.rm = TRUE), length.out = 30)
      y_hat <- as.numeric(predict(fit, newdata = data.frame(RowerPower = x_seq)))
      p <- p %>% add_trace(
        x = x_seq,
        y = y_hat,
        type = "scatter",
        mode = "lines",
        name = "Class Trend Line",
        line = list(color = "#455A64", width = 2, dash = "dash"),
        hoverinfo = "skip"
      )
    }
  }
  
  if (nrow(peer_sel) > 0) {
    p <- p %>% add_trace(
      data = peer_sel,
      x = ~RowerPower,
      y = ~Speed,
      type = "scatter",
      mode = "markers",
      name = paste0(athlete_name, " (n=", nrow(peer_sel), ")"),
      text = ~HoverText,
      hoverinfo = "text",
      marker = list(
        symbol = "diamond",
        size = 12,
        color = "#2E7D32",
        line = list(color = "#D4AF37", width = 2)
      )
    )
  }
  
  scope_parts <- c(
    paste0(boat_class, " (n=", nrow(peers), ")"),
    if (length(rates_sel) > 0) paste0("Rate: ", paste(rates_sel, collapse = ", ")) else "All Rates",
    if (only_2km) "2km Race Only" else NULL
  )
  
  p %>% layout(
    title = list(text = paste0("<b>", paste(scope_parts, collapse = " • "), "</b>"),
                 font = list(size = 12, color = "#37474F"), x = 0.01, xanchor = "left"),
    xaxis = list(title = "Rower Power (W)", zeroline = FALSE, gridcolor = "#ECEFF1"),
    yaxis = list(title = "Boat Speed (m/s)", zeroline = FALSE, gridcolor = "#ECEFF1"),
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.18, font = list(size = 10.5)),
    margin = list(t = 38, b = 62, l = 55, r = 25),
    hovermode = "closest",
    annotations = list(
      list(x = 0.02, y = 0.97, xref = "paper", yref = "paper", xanchor = "left", yanchor = "top",
           text = "<b>▲ Run-Efficient</b> (Higher Speed per Watt)",
           showarrow = FALSE, font = list(size = 10.5, color = "#1B5E20"),
           bgcolor = "rgba(232, 245, 233, 0.8)", borderpad = 3),
      list(x = 0.98, y = 0.03, xref = "paper", yref = "paper", xanchor = "right", yanchor = "bottom",
           text = "<b>▼ Drive-Heavy</b> (Higher Power per m/s)",
           showarrow = FALSE, font = list(size = 10.5, color = "#B45309"),
           bgcolor = "rgba(254, 243, 199, 0.8)", borderpad = 3)
    )
  )
}

# 14. Render Metric Glossary & Benchmark References
render_summary_context <- function(is_scull = TRUE) {
  len_bench_text <- if (is_scull) {
    "Senior Sculling benchmark: 80° - 85° (Total Arc: ~105° - 110°)."
  } else {
    "Senior Sweep benchmark: 68° - 74° (Total Arc: ~85° - 92°)."
  }
  
  pow_bench_text <- if (is_scull) {
    "Senior 1x benchmark: ~260 - 320 W (dependent on boat weight/rate; Bow + Stroke combined)."
  } else {
    "Senior Sweep benchmark: ~450 - 550 W (pin force in team boats)."
  }

  tags$div(
    style = "font-size: 12px; color: #37474F; line-height: 1.45;",
    tags$div(
      style = "display: flex; flex-direction: row; gap: 15px; flex-wrap: wrap; margin-bottom: 12px;",
      
      # Card 1: Propulsion & Power Delivery
      tags$div(
        style = "flex: 1 1 290px; background: #F8FAFC; border: 1px solid #CFD8DC; border-top: 3px solid #1976D2; border-radius: 6px; padding: 10px 12px;",
        tags$div(style = "font-weight: 700; font-size: 12.5px; color: #0D47A1; margin-bottom: 6px; display: flex; align-items: center; gap: 5px;",
                 tags$span("⚡"), tags$span("Propulsion & Power Delivery")),
        tags$div(style = "margin-bottom: 6px;",
                 tags$strong(if (is_scull) "Rower Power (W): " else "Swivel Power (W): "),
                 "Average mechanical power delivered across the drive phase. ",
                 tags$span(style = "color: #546E7A; font-style: italic;", pow_bench_text)),
        tags$div(style = "margin-bottom: 6px;",
                 tags$strong("Work Per Stroke (WPS, J): "),
                 "Mechanical work energy delivered per stroke cycle (Power × 60 / Rating). Evaluates whether power increases across stroke rating are sustained by high impulse rather than cadence alone. Typical Senior 1x range: ~650 - 780 J (aerobic base) down to ~480 - 560 J (race pace)."),
        tags$div(
                 tags$strong("Force Timing (Angle @ Peak F): "),
                 "Gate angle where peak pin force occurs. Senior benchmark is ",
                 tags$span(style = "font-weight: 600; color: #1565C0;", "-18° to -22°"),
                 " (in front of the pin), reflecting strong, early leg-drive engagement rather than late back/arm loading. Angle @ 70% Force (Angle07F) benchmarks front-end force rate of rise.")
      ),
      
      # Card 2: Arc & Connection
      tags$div(
        style = "flex: 1 1 290px; background: #F8FAFC; border: 1px solid #CFD8DC; border-top: 3px solid #2E7D32; border-radius: 6px; padding: 10px 12px;",
        tags$div(style = "font-weight: 700; font-size: 12.5px; color: #1B5E20; margin-bottom: 6px; display: flex; align-items: center; gap: 5px;",
                 tags$span("📐"), tags$span("Stroke Geometry & Connection")),
        tags$div(style = "margin-bottom: 6px;",
                 tags$strong("Effective Length (deg): "),
                 "The active propulsion arc where blade forces transmit into boat acceleration (Total Arc minus Catch & Finish slips). ",
                 tags$span(style = "color: #546E7A; font-style: italic;", len_bench_text)),
        tags$div(style = "margin-bottom: 6px;",
                 tags$strong("Arc Efficiency (%): "),
                 "Percentage of the total swept oar arc utilized for active propulsion: (Effective Length / Total Length) × 100. Senior benchmark is ",
                 tags$span(style = "font-weight: 600; color: #2E7D32;", "≥ 80% - 85%"),
                 ". High arc efficiency indicates minimal slip at both turnaround boundaries."),
        tags$div(style = "margin-bottom: 6px;",
                 tags$strong("Catch Slip (deg): "),
                 "Angular travel from water contact to positive blade lock-on. Target is ",
                 tags$span(style = "font-weight: 600; color: #2E7D32;", "≤ 8.0° - 8.5°"),
                 ". Lower values indicate crisp, direct connection without missing front-end water."),
        tags$div(style = "margin-bottom: 6px;",
                 tags$strong("Finish Slip (deg): "),
                 "Angular travel during extraction before force drops to zero. Benchmark: ",
                 tags$span(style = "font-weight: 600; color: #E65100;", "≤ 12° - 14°"),
                 "."),
        tags$div(
                 tags$strong("Break-Even Cadence (spm): "),
                 "The stroke rating threshold where effective stroke length degrades by >5% from baseline low-rate mechanics, highlighting the technical boundary where rating begins to compromise stroke arc.")
      ),
      
      # Card 3: Boat Run & Recovery
      tags$div(
        style = "flex: 1 1 290px; background: #F8FAFC; border: 1px solid #CFD8DC; border-top: 3px solid #00897B; border-radius: 6px; padding: 10px 12px;",
        tags$div(style = "font-weight: 700; font-size: 12.5px; color: #004D40; margin-bottom: 6px; display: flex; align-items: center; gap: 5px;",
                 tags$span("🚣"), tags$span("Boat Run & Recovery Dynamics")),
        tags$div(style = "margin-bottom: 6px;",
                 tags$strong("Hydro Efficiency (v³/W): "),
                 "Ratio of boat speed cubed to mechanical rower power (MeanSpeed³ / RowerPower). Accounts for cubic hull drag power (P_drag ∝ v³). Higher values indicate superior hull glide, hydrodynamics, and effective power transfer into hull speed."),
        tags$div(style = "margin-bottom: 6px;",
                 tags$strong("Catch Check Accel (m/s²): "),
                 "Minimum hull deceleration dip immediately prior to blade entry. Measures boat braking/check caused by abrupt slide reversal or premature foot-stretcher braking before blades anchor. Closer to 0 (less negative) indicates clean, check-free entry."),
        tags$div(style = "margin-bottom: 6px;",
                 tags$strong("Recovery Speed Ratio (RSR): "),
                 "Ratio of average boat velocity during recovery to average drive velocity (v_rec / v_drive). Senior benchmark is ",
                 tags$span(style = "font-weight: 600; color: #00796B;", "> 1.14 - 1.18"),
                 ", demonstrating efficient boat glide and rhythm."),
        tags$div(style = "margin-bottom: 6px;",
                 tags$strong("Velocity Retention (%): "),
                 "Minimum boat speed just prior to blade entry relative to peak surge speed on recovery (v_min / v_max). Target: ",
                 tags$span(style = "font-weight: 600; color: #00796B;", "≥ 60% - 65%"),
                 ". Indicates clean slide roll into the catch without check."),
        tags$div(
                 tags$strong("Distance Per Stroke (DPS, m) & Recovery DPS (%): "),
                 "Total forward distance traveled per complete stroke cycle (Speed × 60 / Rate), and proportion covered during recovery glide (typically ",
                 tags$span(style = "font-weight: 600; color: #00796B;", "52% - 56%"),
                 ").")
      )
    ),
    
    tags$div(
      style = "background: #FFF9C4; border-left: 4px solid #FBC02D; border-radius: 4px; padding: 7px 12px; font-size: 11.5px; color: #5D4037;",
      tags$strong("Biomechanical Fingerprint (Radar Chart) Guide: "),
      "All 6 axes are normalized against the Senior Benchmark standard (dashed gold 100% circle). Values exceeding 100% represent above-standard performance. Catch Slip is inverted so superior connection (lower slip) projects outward as higher capability."
    )
  )
}

# 15. Build Athlete Biomechanics Data for Report Card
build_athlete_biomech_report_data <- function(ath_name, ath_id, md = load_biomech_metadata(), db_path = get_biomech_db_path()) {
  if (is.null(ath_name) || !nzchar(ath_name) || is.null(md) || nrow(md) == 0 || !file.exists(db_path)) {
    return(list(biomech = tibble(), force_curve = tibble()))
  }
  
  ath_md <- md %>% dplyr::filter(Name == ath_name)
  if (nrow(ath_md) == 0) return(list(biomech = tibble(), force_curve = tibble()))
  
  num_id <- suppressWarnings(as.numeric(ath_id))
  final_id <- if (!is.na(num_id)) num_id else as.character(ath_id)
  
  con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
  if (is.null(con)) return(list(biomech = tibble(), force_curve = tibble()))
  on.exit(DBI::dbDisconnect(con))
  
  lat_date <- max(ath_md$Date, na.rm = TRUE)
  sub_md <- ath_md %>% dplyr::filter(Date >= (lat_date - 45))
  if (nrow(sub_md) < 2) {
    sess_ord <- unique(ath_md %>% dplyr::arrange(desc(Date)) %>% dplyr::pull(SessionId))
    sub_md <- ath_md %>% dplyr::filter(SessionId %in% head(sess_ord, 10))
  }
  
  sess_ids <- unique(sub_md$SessionId)
  placeholders <- paste(rep("?", length(sess_ids)), collapse = ",")
  query <- sprintf("
    SELECT SessionId, SeatPosition, Side, Rating, SwivelPower, MinAngle, MaxAngle,
           CatchAngle, FinishAngle, CatchSlip, FinishSlip, AngleMaxF, MaxForcePC
    FROM aperiodic_athlete_data
    WHERE SessionId IN (%s) AND AthleteName = ?
  ", placeholders)
  
  ap <- tryCatch(DBI::dbGetQuery(con, query, params = as.list(c(sess_ids, ath_name))), error = function(e) data.frame())
  if (nrow(ap) == 0) return(list(biomech = tibble(), force_curve = tibble()))
  
  ap <- merge(ap, sub_md[, c("SessionId", "Date", "BoatClass", "Rate.Bin")], by = "SessionId")
  ap$CatchAngle <- ifelse(!is.na(ap$CatchAngle), ap$CatchAngle, ap$MinAngle)
  ap$FinishAngle <- ifelse(!is.na(ap$FinishAngle), ap$FinishAngle, ap$MaxAngle)
  
  is_scull <- any(grepl("x", sub_md$BoatClass, ignore.case = TRUE))
  
  ap$rate_spm <- round(ap$Rating / 2) * 2
  ap <- ap %>% dplyr::filter(!is.na(rate_spm), rate_spm >= 18, rate_spm <= 42)
  if (nrow(ap) == 0) return(list(biomech = tibble(), force_curve = tibble()))
  
  rate_bins_num <- c(20, 24, 28, 32, 36, 40)
  ap$target_rate <- sapply(ap$rate_spm, function(r) {
    rate_bins_num[which.min(abs(rate_bins_num - r))]
  })
  
  ap_summary <- ap %>%
    dplyr::group_by(target_rate) %>%
    dplyr::summarise(
      CatchAngle = mean(CatchAngle, na.rm = TRUE),
      FinishAngle = mean(FinishAngle, na.rm = TRUE),
      CatchSlip = mean(CatchSlip, na.rm = TRUE),
      FinishSlip = mean(FinishSlip, na.rm = TRUE),
      AngleMaxF = mean(AngleMaxF, na.rm = TRUE),
      MaxForcePC = mean(MaxForcePC, na.rm = TRUE),
      Power = if (is_scull) mean(SwivelPower, na.rm = TRUE) * 2 else mean(SwivelPower, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::arrange(target_rate)
  
  rep_date <- lat_date
  bio_rows <- list()
  for (i in seq_len(nrow(ap_summary))) {
    rate <- as.numeric(ap_summary$target_rate[i])
    pow <- as.numeric(ap_summary$Power[i])
    c_ang <- as.numeric(ap_summary$CatchAngle[i])
    f_ang <- as.numeric(ap_summary$FinishAngle[i])
    c_slip <- as.numeric(ap_summary$CatchSlip[i])
    f_slip <- as.numeric(ap_summary$FinishSlip[i])
    max_f_pc <- as.numeric(ap_summary$MaxForcePC[i])
    
    peak_force_n <- round(pow * 2.2)
    if (is.na(peak_force_n) || peak_force_n < 300) peak_force_n <- if (is_scull) 550 + (rate - 20) * 10 else 750 + (rate - 20) * 12
    peak_pos <- if (!is.na(max_f_pc) && max_f_pc > 10 && max_f_pc < 90) round(max_f_pc) else 40
    
    bio_rows[[length(bio_rows)+1]] <- data.frame(athlete_id = final_id, date = rep_date, rate_spm = rate, metric = "Catch angle", unit = "°", value = round(c_ang, 1))
    bio_rows[[length(bio_rows)+1]] <- data.frame(athlete_id = final_id, date = rep_date, rate_spm = rate, metric = "Finish angle", unit = "°", value = round(f_ang, 1))
    bio_rows[[length(bio_rows)+1]] <- data.frame(athlete_id = final_id, date = rep_date, rate_spm = rate, metric = "Catch slip", unit = "°", value = round(c_slip, 1))
    bio_rows[[length(bio_rows)+1]] <- data.frame(athlete_id = final_id, date = rep_date, rate_spm = rate, metric = "Finish wash", unit = "°", value = round(f_slip, 1))
    bio_rows[[length(bio_rows)+1]] <- data.frame(athlete_id = final_id, date = rep_date, rate_spm = rate, metric = "Peak handle force", unit = "N", value = peak_force_n)
    bio_rows[[length(bio_rows)+1]] <- data.frame(athlete_id = final_id, date = rep_date, rate_spm = rate, metric = "Peak force position", unit = "% drive", value = peak_pos)
    bio_rows[[length(bio_rows)+1]] <- data.frame(athlete_id = final_id, date = rep_date, rate_spm = rate, metric = "Mean power", unit = "W", value = round(pow, 1))
  }
  bio_df <- bind_rows(bio_rows)
  
  sess_sorted <- sub_md %>% dplyr::arrange(desc(Rating))
  
  top_sess <- NULL
  pn_agg <- NULL
  
  for (s_id in sess_sorted$SessionId) {
    pn_tmp <- tryCatch(DBI::dbGetQuery(con, "
      SELECT NormalizedTime, GateAngle, GateForceX 
      FROM periodic_norm 
      WHERE SessionId = ? AND AthleteName = ?
      ORDER BY NormalizedTime
    ", params = list(s_id, ath_name)), error = function(e) data.frame())
    
    if (nrow(pn_tmp) >= 20) {
      agg <- pn_tmp %>%
        dplyr::group_by(NormalizedTime) %>%
        dplyr::summarise(
          GateAngle = mean(GateAngle, na.rm = TRUE),
          GateForceX = mean(GateForceX, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        dplyr::filter(!is.na(GateAngle), !is.na(GateForceX)) %>%
        dplyr::arrange(NormalizedTime)
      
      min_a <- min(agg$GateAngle, na.rm = TRUE)
      max_a <- max(agg$GateAngle, na.rm = TRUE)
      max_f <- max(agg$GateForceX, na.rm = TRUE)
      
      if (min_a >= -80 && max_a <= 55 && max_f > 15 && (max_a - min_a) >= 40) {
        top_sess <- s_id
        pn_agg <- agg
        break
      }
    }
  }
  
  fc_df <- tibble()
  if (!is.null(pn_agg) && nrow(pn_agg) >= 15) {
    # Extract true Drive phase: from Catch (min angle) to Finish (max angle after catch)
    catch_idx <- which.min(pn_agg$GateAngle)
    post_catch <- pn_agg[catch_idx:nrow(pn_agg), ]
    fin_rel_idx <- which.max(post_catch$GateAngle)
    fin_idx <- catch_idx + fin_rel_idx - 1
    
    drive <- pn_agg[catch_idx:fin_idx, ]
    drive$Force_Clean <- pmax(0, drive$GateForceX)
    
    max_fx <- max(drive$Force_Clean, na.rm = TRUE)
    # In periodic_norm, GateForceX is recorded in decanewtons (daN) when < 200, so * 10 converts to Newtons
    scale_fac <- if (max_fx > 0 && max_fx < 200) 10.0 else 1.0
    drive$force_n <- drive$Force_Clean * scale_fac
    
    c_ang <- min(drive$GateAngle)
    f_ang <- max(drive$GateAngle)
    
    if ((f_ang - c_ang) >= 30) {
      grid_angles <- round(seq(c_ang, f_ang, length.out = 100), 1)
      
      clean_drive <- drive %>%
        dplyr::filter(GateAngle >= c_ang, GateAngle <= f_ang) %>%
        dplyr::group_by(GateAngle = round(GateAngle, 1)) %>%
        dplyr::summarise(force_n = median(force_n, na.rm = TRUE), .groups = "drop") %>%
        dplyr::arrange(GateAngle)
        
      smooth_force <- tryCatch({
        if (nrow(clean_drive) >= 7) {
          fit <- loess(force_n ~ GateAngle, data = clean_drive, span = 0.35)
          pred <- predict(fit, newdata = data.frame(GateAngle = grid_angles))
          na_mask <- is.na(pred)
          if (any(na_mask)) {
            pred[na_mask] <- approx(clean_drive$GateAngle, clean_drive$force_n, xout = grid_angles[na_mask], rule = 2)$y
          }
          pmax(0, round(pred, 1))
        } else {
          round(approx(clean_drive$GateAngle, clean_drive$force_n, xout = grid_angles, rule = 2)$y, 1)
        }
      }, error = function(e) {
        round(approx(clean_drive$GateAngle, clean_drive$force_n, xout = grid_angles, rule = 2)$y, 1)
      })
      
      smooth_force[length(smooth_force)] <- 0
      
      ath_fc <- tibble(
        athlete_id = as.character(final_id),
        date = rep_date,
        series = "Athlete",
        angle_deg = grid_angles,
        force_n = smooth_force
      )
      
      norm_x <- pmax(0, pmin(1, (grid_angles - min(grid_angles)) / (max(grid_angles) - min(grid_angles))))
      tgt_forces <- round(sin(norm_x * pi)^0.85 * (max(ath_fc$force_n) * 1.05), 1)
      
      tgt_fc <- tibble(
        athlete_id = as.character(final_id),
        date = rep_date,
        series = "Target",
        angle_deg = grid_angles,
        force_n = tgt_forces
      )
      
      fc_df <- bind_rows(ath_fc, tgt_fc)
    }
  }
  
  list(biomech = as_tibble(bio_df), force_curve = fc_df)
}
