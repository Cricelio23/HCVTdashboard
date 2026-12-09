app_config <- function() {
  pathogens <- c(
    SC2_N_norm_PMMoV = "SARS-CoV-2", Noro_G2_norm_PMMoV = "Norovirus",
    HAdV_F_norm_PMMoV = "Human Adenovirus Group F", Rotavirus_norm_PMMoV = "Rotavirus",
    EV.D68_norm_PMMoV = "Enterovirus D68", HAV_norm_PMMoV = "Hepatitis A Virus",
    C_auris_norm_PMMoV = "Candida auris", RSV_norm_PMMoV = "RSV", HMPV_4_norm_PMMoV = "HMPV",
    InfA_H1_norm_PMMoV = "H1", InfA_H3_norm_PMMoV = "H3", InfA_H5_norm_PMMoV = "H5",
    Influenza_A_norm_PMMoV = "Influenza A", Influenza_B_norm_PMMoV = "Influenza B",
    MPXV_dD14.16_norm_PMMoV = "Mpox Clade Ib", MPXV_G2R_norm_PMMoV = "Mpox Clade II",
    Parvo_B19_norm_PMMoV = "Parvovirus", MeV_norm_PMMoV = "Measles",
    WNV_norm_PMMoV = "West Nile Virus", TB_RD9_norm_PMMoV = "M. Tuberculosis",
    NDM_norm_PMMoV = "blaNDM")
  list(
    pathogens = pathogens,
    # Historical column names remain stable internal pathogen IDs only.
    # Every analytical value now comes from an unnormalized concentration.
    concentration_basis = "unnormalized_v1",
    source_columns = stats::setNames(sub("_norm_PMMoV$", "_gc_g_dry_weight", names(pathogens)), names(pathogens)),
    # Only the cities shown are processed.
    cities = c("Merced", "Modesto", "Turlock", "Davis", "Woodland"),#, "Sacramento"
    reporting_cities = c("Merced", "Modesto", "Turlock", "Davis", "Woodland"),#, "Sacramento"
    counties = list(Yolo = c("Davis", "Woodland")),
    summary_counties = list(Merced = "Merced", Stanislaus = c("Modesto", "Turlock"), Yolo = c("Davis", "Woodland")),
    selected = names(pathogens)[pathogens %in% c("SARS-CoV-2", "Norovirus", "Enterovirus D68",
      "Hepatitis A Virus", "Candida auris", "RSV", "HMPV", "Influenza A", "Influenza B",
      "West Nile Virus", "M. Tuberculosis", "blaNDM")],
    optional_pathogens = c("WNV_norm_PMMoV", "TB_RD9_norm_PMMoV", "NDM_norm_PMMoV"),
    seasonal = c("RSV_norm_PMMoV", "HMPV_4_norm_PMMoV", "InfA_H1_norm_PMMoV",
      "InfA_H3_norm_PMMoV", "InfA_H5_norm_PMMoV", "Influenza_A_norm_PMMoV",
      "Influenza_B_norm_PMMoV", "EV.D68_norm_PMMoV", "Rotavirus_norm_PMMoV"),
    respiratory = c("SC2_N_norm_PMMoV", "EV.D68_norm_PMMoV", "RSV_norm_PMMoV",
      "HMPV_4_norm_PMMoV", "InfA_H1_norm_PMMoV", "InfA_H3_norm_PMMoV",
      "InfA_H5_norm_PMMoV", "Influenza_A_norm_PMMoV", "Influenza_B_norm_PMMoV"),
    gastrointestinal = c("Noro_G2_norm_PMMoV", "HAdV_F_norm_PMMoV",
      "Rotavirus_norm_PMMoV", "HAV_norm_PMMoV"),
    trend_days = 14L, recent_days = 14L, min_positive = 3L, moving_days = 7L,
    data_refresh = list(timezone = "America/Los_Angeles"),
    city_pathogen = list(default_city = "Merced", default_pathogen = "SC2_N_norm_PMMoV",
      default_window = 730L, raw_cap_prob = .95,
      windows = c(month1 = 30L, months6 = 183L, year1 = 365L, years2 = 730L, all_history = 0L)),
    # Growth alerts (ww_functions/). Thresholds are calibrated once with
    # tools/calibrate_ww.R and kept fixed in the CSV below.
    # Modesto is excluded: its CDPH data are in copies/L, not gc/g dry weight.
    # Remove it from exclude_cities once its data are current and in comparable units.
    ww_alerts = list(exclude_cities = "Modesto", state = "CA",
      thresholds_file = "config/ww_thresholds.csv", default_threshold = 62,
      # Growth alerts are fitted on all the data, so an alert already running where the figure starts is detected.
      # `history_years` only limits what is shown (NULL = all of it).
      history_years = 2,
      # An alert may start only if at least this many of the last 5 samples were quantified. HMPV, seasonal with many
      # non-detects at low levels, uses 2 (sensitivity analysis: earlier onset, no summer alerts).
      min_quantified = 3L,
      min_quantified_by_target = c(HMPV_4 = 2L),
      # Only series with enough detections get the growth-alert analysis (the rest show detection only): at least `enter`
      # samples with a detection in the last `window_days` days (30 in 18 months) to start, and it stays until it falls below `exit`.
      eligibility = list(window_days = 548L, enter = 30L, exit = 25L)),
    preprocessing = list(version = 11L, winsor_prob = .99, window_days = 14L,
      quantile_type = 7L, min_window_samples = 1L, min_reference_samples = 3L,
      # Winsorization is only computed for the most recent years; older samples keep their raw value.
      winsor_years = 3),
    wval = list(method_version = "CDC August 2026 / local implementation",
      assume_same_method = TRUE, latest_available_week = TRUE, zero_rule = "half_reference_positive_minimum",
      months = 24L, baseline_prob = .10, winsor_prob = .99, quantile_type = 7L,
      min_days = 56L, min_weeks = 8L,
      established_days = c(covid = 182L, influenza = 365L, rsv = 365L),
      pathogens = c(SC2_N_norm_PMMoV = "covid", Influenza_A_norm_PMMoV = "influenza", RSV_norm_PMMoV = "rsv"),
      cuts = list(covid = c(2.6, 4.9, 7.9, 11.6), influenza = c(2.4, 5.5, 10.2, 15.6),
        rsv = c(1.7, 3.4, 5.4, 8.1))),
    # max_lag_days: a location that is behind the latest sample of the dataset keeps its own last-sample date as the
    # reference for its level, as long as that date is at most this many days older (otherwise the level is NA).
    wlevel = list(months = 24L, exclude_days = 7L, recent_week_days = 7L, max_lag_days = 14L,
      min_history_weeks = 78L, ndm_min_history_weeks = 10L, quantile_type = 7L,
      pathogens = list(covid = "SC2_N_norm_PMMoV",
        influenza = c("Influenza_A_norm_PMMoV", "InfA_H1_norm_PMMoV", "InfA_H3_norm_PMMoV"),
        rsv = "RSV_norm_PMMoV", ndm = "NDM_norm_PMMoV",
        detection = c("InfA_H5_norm_PMMoV", "HAV_norm_PMMoV", "C_auris_norm_PMMoV",
          "MPXV_dD14.16_norm_PMMoV", "MPXV_G2R_norm_PMMoV", "Parvo_B19_norm_PMMoV",
          "MeV_norm_PMMoV", "WNV_norm_PMMoV", "TB_RD9_norm_PMMoV")),
      probs = list(covid = c(.25, .50, .85, .95), influenza = c(.60, .80, .95, .99),
        rsv = c(.60, .80, .90, .99), seasonal = c(.60, .80, .95, .98),
        nonseasonal = c(.25, .50, .85, .95), ndm = c(.25, .50, .80, .90))),
    scan_url = "https://storage.googleapis.com/wastewater-dev-data/scan.csv",
    cdph_url = "https://data.chhs.ca.gov/api/3/action/datastore_search",
    cdph_resource = "2742b824-3736-4292-90a9-7fad98e94c06",
    data_mode = Sys.getenv("HCVT_DATA_MODE", "auto"),
    snapshot = Sys.getenv("HCVT_DATA_FILE", "data.csv")
  )
}

get_config <- function(params = NULL, config = app_config()) {
  if (!is.null(params)) config$params <- params
  config
}
