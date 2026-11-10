# Forest impact calculations aligned with the web app
# (ForestImpactCalculator.tsx and src/utils/treeCalculations.ts).

TREE_GROWTH_FACTORS <- list(
  year_1 = 0.05,
  year_2 = 0.15,
  year_3 = 0.30,
  year_4 = 0.50,
  year_5 = 0.70,
  year_6_to_10 = 0.80,
  year_11_to_20 = 0.90,
  year_21_plus = 1.00
)

TREE_AGE_GROWTH_FACTORS <- list(
  age_1 = 0.05,
  age_2 = 0.15,
  age_3 = 0.30,
  age_4 = 0.50,
  age_5 = 0.70,
  age_6 = 0.85,
  age_7_to_20 = 0.95,
  age_21_to_50 = 0.90,
  age_50_plus = 0.85
)

BIODIVERSITY_GROWTH_FACTORS <- list(
  year_1 = 0.10,
  year_2 = 0.25,
  year_3 = 0.45,
  year_4 = 0.65,
  year_5 = 0.80,
  year_6 = 0.90,
  year_7_plus = 0.95
)

SOIL_CARBON_MODIFIER <- 0.1
PRECIP_TO_RESILIENCE <- 0.001
BIODIVERSITY_TIME_BONUS <- 0.05
RESILIENCE_TIME_BONUS <- 0.03
WATER_ANNUAL_IMPROVEMENT <- 0.3
WATER_ANNUAL_DEGRADATION <- 0.5
AIR_ANNUAL_IMPROVEMENT <- 0.7
AIR_ANNUAL_DEGRADATION <- 1.0
MAX_WATER <- 95
MAX_AIR <- 95
MAX_AIR_DEGRADATION <- -80
CAR_EMISSIONS_PER_YEAR <- 4600
FLIGHT_NY_LONDON <- 986
HOUSEHOLD_ELECTRICITY_PER_YEAR <- 7500
PERCENT_SUM_TOLERANCE <- 0.01

get_planting_growth_factor <- function(year) {
  if (year <= 1) return(TREE_GROWTH_FACTORS$year_1)
  if (year == 2) return(TREE_GROWTH_FACTORS$year_2)
  if (year == 3) return(TREE_GROWTH_FACTORS$year_3)
  if (year == 4) return(TREE_GROWTH_FACTORS$year_4)
  if (year == 5) return(TREE_GROWTH_FACTORS$year_5)
  if (year <= 10) return(TREE_GROWTH_FACTORS$year_6_to_10)
  if (year <= 20) return(TREE_GROWTH_FACTORS$year_11_to_20)
  TREE_GROWTH_FACTORS$year_21_plus
}

get_age_growth_factor <- function(age) {
  if (age <= 1) return(TREE_AGE_GROWTH_FACTORS$age_1)
  if (age <= 2) return(TREE_AGE_GROWTH_FACTORS$age_2)
  if (age <= 3) return(TREE_AGE_GROWTH_FACTORS$age_3)
  if (age <= 4) return(TREE_AGE_GROWTH_FACTORS$age_4)
  if (age <= 5) return(TREE_AGE_GROWTH_FACTORS$age_5)
  if (age <= 6) return(TREE_AGE_GROWTH_FACTORS$age_6)
  if (age <= 20) return(TREE_AGE_GROWTH_FACTORS$age_7_to_20)
  if (age <= 50) return(TREE_AGE_GROWTH_FACTORS$age_21_to_50)
  TREE_AGE_GROWTH_FACTORS$age_50_plus
}

get_biodiversity_growth_factor <- function(year) {
  if (year <= 1) return(BIODIVERSITY_GROWTH_FACTORS$year_1)
  if (year == 2) return(BIODIVERSITY_GROWTH_FACTORS$year_2)
  if (year == 3) return(BIODIVERSITY_GROWTH_FACTORS$year_3)
  if (year == 4) return(BIODIVERSITY_GROWTH_FACTORS$year_4)
  if (year == 5) return(BIODIVERSITY_GROWTH_FACTORS$year_5)
  if (year == 6) return(BIODIVERSITY_GROWTH_FACTORS$year_6)
  BIODIVERSITY_GROWTH_FACTORS$year_7_plus
}

mean_biodiversity_growth_factor <- function(years) {
  if (!is.finite(years) || years < 1) return(NA_real_)
  sum(vapply(seq_len(years), get_biodiversity_growth_factor, numeric(1))) / years
}

calculate_cumulative_carbon <- function(mature_annual_rate, years) {
  if (!is.finite(mature_annual_rate) || !is.finite(years) || years < 1) return(0)
  factors <- vapply(seq_len(as.integer(years)), get_planting_growth_factor, numeric(1))
  sum(mature_annual_rate * factors)
}

calculate_clear_cutting_carbon <- function(mature_annual_rate, tree_age, simulation_years) {
  immediate <- 0
  if (tree_age >= 1) {
    immediate <- sum(vapply(seq_len(tree_age), function(age) {
      mature_annual_rate * get_age_growth_factor(age)
    }, numeric(1)))
  }
  lost_future <- 0
  if (simulation_years >= 1) {
    lost_future <- sum(vapply(seq_len(simulation_years), function(year) {
      mature_annual_rate * get_age_growth_factor(tree_age + year)
    }, numeric(1)))
  }
  list(immediate = immediate, lost_future = lost_future, total = immediate + lost_future)
}

yearly_planting_curve <- function(mature_annual, years) {
  annual <- vapply(seq_len(years), function(year) {
    mature_annual * get_planting_growth_factor(year)
  }, numeric(1))
  data.frame(year = seq_len(years), annual = annual, cumulative = cumsum(annual))
}

require_simulation_years <- function(years) {
  years <- suppressWarnings(as.numeric(years)[1])
  if (length(years) != 1 || !is.finite(years) || years < 1) {
    stop("simulation_years must be a positive number.")
  }
  as.integer(round(years))
}

require_tree_age <- function(tree_age) {
  tree_age <- suppressWarnings(as.numeric(tree_age)[1])
  if (length(tree_age) != 1 || !is.finite(tree_age) || tree_age < 1) {
    stop("tree_age must be at least 1 for clear-cutting.")
  }
  as.integer(round(tree_age))
}

require_mode <- function(mode) {
  if (length(mode) != 1 || !mode %in% c("planting", "clear-cutting")) {
    stop("mode must be \"planting\" or \"clear-cutting\".")
  }
  mode
}

format_kg <- function(x, digits = 1) {
  format(round(x, digits), big.mark = ",", scientific = FALSE, trim = TRUE, nsmall = digits)
}

format_count <- function(x) {
  format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
}

# Signed stand total. Clear-cutting is negative so charts show a loss.
stand_carbon <- function(mature_annual, years, mode, tree_age = NA_integer_) {
  if (mode == "planting") {
    total <- calculate_cumulative_carbon(mature_annual, years)
    return(list(
      total = total,
      immediate = NA_real_,
      lost_future = NA_real_,
      annual = total / years,
      mature_annual = mature_annual
    ))
  }
  released <- calculate_clear_cutting_carbon(mature_annual, tree_age, years)
  total <- -released$total
  list(
    total = total,
    immediate = released$immediate,
    lost_future = released$lost_future,
    annual = total / years,
    mature_annual = mature_annual
  )
}

pad_vector <- function(x, n, fill) {
  if (n <= 0) return(x[0])
  if (length(x) == 0) return(rep(fill, n))
  if (length(x) >= n) return(x[seq_len(n)])
  c(x, rep(fill, n - length(x)))
}

split_semicolon <- function(value) {
  if (length(value) == 0 || is.null(value) || all(is.na(value))) return(character(0))
  text <- paste(as.character(value[!is.na(value)]), collapse = ";")
  if (!nzchar(text)) return(character(0))
  parts <- trimws(strsplit(text, ";", fixed = TRUE)[[1]])
  parts[nzchar(parts)]
}

# Largest-remainder allocation so integer counts sum to `total`.
allocate_integer_counts <- function(total, weights) {
  n <- length(weights)
  if (n == 0) return(integer(0))
  target <- suppressWarnings(as.integer(round(total)))
  if (length(target) != 1 || is.na(target) || target <= 0) return(rep(0L, n))
  w <- as.numeric(weights)
  if (any(!is.finite(w)) || sum(w) <= 0) w <- rep(1, n)
  w <- w / sum(w)
  raw <- target * w
  counts <- floor(raw)
  leftover <- target - sum(counts)
  if (leftover > 0) {
    order_idx <- order(-(raw - counts), seq_len(n))
    counts[order_idx[seq_len(leftover)]] <- counts[order_idx[seq_len(leftover)]] + 1
  }
  as.integer(counts)
}

# Web app uses the given shares only when they sum to 100. Otherwise each
# species gets an equal share (percentagesSumTo100 in src/utils/geo.ts).
species_weights <- function(percentages) {
  n <- length(percentages)
  if (n == 0) return(list(weights = numeric(0), equal_split = FALSE))
  equal <- rep(1 / n, n)
  pct <- suppressWarnings(as.numeric(percentages))
  if (any(!is.finite(pct)) || abs(sum(pct) - 100) >= PERCENT_SUM_TOLERANCE) {
    return(list(weights = equal, equal_split = TRUE))
  }
  list(weights = pct / sum(pct), equal_split = FALSE)
}

scalar_number <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  val <- suppressWarnings(as.numeric(x[[1]]))
  if (length(val) == 0 || !is.finite(val)) NA_real_ else val
}

weighted_mean <- function(values, weights) {
  values <- suppressWarnings(as.numeric(values))
  weights <- suppressWarnings(as.numeric(weights))
  if (length(values) == 0) return(NA_real_)
  ok <- is.finite(values) & is.finite(weights) & weights > 0
  if (!any(ok)) {
    finite <- values[is.finite(values)]
    if (length(finite) == 0) return(NA_real_)
    return(mean(finite))
  }
  sum(values[ok] * weights[ok]) / sum(weights[ok])
}

clamp_number <- function(x, lower, upper) {
  pmin(upper, pmax(lower, x))
}

log10_count <- function(total_trees) {
  log10(max(total_trees, 1))
}

calculate_environmental_metrics <- function(mode, years, latitude, total_trees,
                                            biodiversity_base, resilience_base,
                                            precipitation, temperature) {
  mode <- require_mode(mode)
  years <- require_simulation_years(years)
  direction <- if (mode == "planting") 1 else -1
  size_bonus <- direction * min(1, log10_count(total_trees) * 0.2)
  bio_time <- direction * min(1, years * BIODIVERSITY_TIME_BONUS)
  res_time <- direction * min(1, years * RESILIENCE_TIME_BONUS)

  biodiversity <- if (!is.finite(biodiversity_base)) {
    NA_real_
  } else {
    clamp_number(biodiversity_base + bio_time + size_bonus, 0, 5)
  }

  resilience <- resilience_base
  if (is.finite(resilience) && is.finite(precipitation)) {
    resilience <- resilience + precipitation * PRECIP_TO_RESILIENCE
  }
  resilience <- if (!is.finite(resilience)) {
    NA_real_
  } else {
    clamp_number(resilience + res_time + size_bonus, 0, 5)
  }

  abs_lat <- if (is.finite(latitude)) abs(latitude) else NA_real_
  if (!is.finite(precipitation)) {
    water_base <- if (!is.finite(abs_lat)) {
      75
    } else if (abs_lat < 30) {
      85
    } else if (abs_lat < 60) {
      75
    } else {
      70
    }
  } else {
    precip_bonus <- if (precipitation > 1500) {
      15
    } else if (precipitation > 1000) {
      10
    } else if (precipitation > 500) {
      5
    } else {
      0
    }
    water_base <- max(60, min(90, 70 + precip_bonus))
  }

  climate_known <- is.finite(temperature) && is.finite(precipitation)
  if (!climate_known) {
    air_base <- if (!is.finite(abs_lat)) {
      60
    } else if (abs_lat < 30) {
      70
    } else if (abs_lat < 60) {
      60
    } else {
      50
    }
  } else {
    temp_bonus <- if (temperature > 20) 5 else if (temperature > 10) 0 else -5
    precip_air <- if (precipitation > 1000) 3 else if (precipitation > 500) 0 else -3
    air_base <- max(40, min(80, 60 + temp_bonus + precip_air))
  }

  if (mode == "planting") {
    water_retention <- clamp_number(
      water_base + years * WATER_ANNUAL_IMPROVEMENT + min(10, log10_count(total_trees) * 2),
      0,
      MAX_WATER
    )
    air_quality <- clamp_number(
      air_base + years * AIR_ANNUAL_IMPROVEMENT + min(15, log10_count(total_trees) * 3),
      0,
      MAX_AIR
    )
  } else {
    water_retention <- clamp_number(
      water_base - years * WATER_ANNUAL_DEGRADATION - min(15, log10_count(total_trees) * 3),
      0,
      MAX_WATER
    )
    immediate_air <- min(30, log10_count(total_trees) * 5)
    air_quality <- max(MAX_AIR_DEGRADATION, -(immediate_air + years * AIR_ANNUAL_DEGRADATION))
  }

  growth <- mean_biodiversity_growth_factor(years)
  list(
    biodiversity = biodiversity,
    resilience = resilience,
    water_retention = water_retention,
    air_quality = air_quality,
    average_biodiversity = if (is.finite(biodiversity)) biodiversity * growth else NA_real_,
    average_resilience = if (is.finite(resilience)) resilience * growth else NA_real_
  )
}

read_csv_table <- function(file_path, nrows = -1) {
  df <- utils::read.csv(
    file_path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    nrows = nrows
  )
  if (ncol(df) > 0) names(df)[1] <- sub("^\ufeff", "", names(df)[1], useBytes = TRUE)
  df
}

detect_csv_format <- function(file_path) {
  headers <- names(read_csv_table(file_path, nrows = 0))
  if (length(headers) == 0) return("unknown")
  headers <- tolower(headers)
  if ("timestamp" %in% headers && "tree_names" %in% headers) return("webapp")
  if ("land_id" %in% headers || "plot_id" %in% headers) return("plot")
  "unknown"
}

parse_webapp_csv <- function(file_path) {
  raw <- read_csv_table(file_path)
  if (nrow(raw) < 1) stop("Web app CSV has no data rows: ", file_path)
  row <- raw[1, , drop = FALSE]

  tree_names <- split_semicolon(row$tree_names)
  if (length(tree_names) == 0) tree_names <- "Unknown"
  n_trees <- length(tree_names)

  raw_scientific <- split_semicolon(row$tree_scientific_names)
  raw_rates <- suppressWarnings(as.numeric(split_semicolon(row$tree_carbon_rates_kg_co2_year)))
  raw_pcts <- suppressWarnings(as.numeric(split_semicolon(row$tree_percentages)))

  tree_data <- data.frame(
    name = tree_names,
    scientific_name = pad_vector(raw_scientific, n_trees, NA_character_),
    carbon_per_tree = pad_vector(raw_rates, n_trees, NA_real_),
    percentage = pad_vector(raw_pcts, n_trees, NA_real_),
    stringsAsFactors = FALSE
  )

  list(
    format = "webapp",
    n_rows = nrow(raw),
    rate_count = length(raw_rates),
    name_count = n_trees,
    tree_data = tree_data,
    simulation_years = scalar_number(row$simulation_years),
    latitude = scalar_number(row$latitude),
    longitude = scalar_number(row$longitude),
    area_ha = scalar_number(row$area_hectares),
    total_trees = scalar_number(row$total_trees),
    spacing = scalar_number(row$spacing_meters),
    density = scalar_number(row$density_trees_hectare),
    soil_carbon = scalar_number(row$soil_carbon_g_kg),
    soil_ph = scalar_number(row$soil_ph),
    temperature = scalar_number(row$temperature_c),
    precipitation = scalar_number(row$precipitation_mm),
    annual_carbon = scalar_number(row$annual_carbon_sequestration_kg_co2_year),
    total_carbon = scalar_number(row$total_carbon_kg_co2),
    biodiversity = scalar_number(row$biodiversity_impact),
    resilience = scalar_number(row$forest_resilience),
    water_retention = scalar_number(row$water_retention_percent),
    air_quality = scalar_number(row$air_quality_improvement_percent),
    average_biodiversity = scalar_number(row$average_biodiversity),
    average_resilience = scalar_number(row$average_resilience)
  )
}

parse_plot_csv <- function(file_path) {
  df <- read_csv_table(file_path)
  if (!"land_id" %in% names(df) && "plot_id" %in% names(df)) df$land_id <- df$plot_id
  if (!"carbon_per_tree" %in% names(df) && "carbon_per_ha" %in% names(df)) {
    # Older notebooks used this column name for the per-tree mature rate.
    df$carbon_per_tree <- df$carbon_per_ha
  }
  list(format = "plot", land_data = df)
}

first_number <- function(values, fallback = NA_real_) {
  values <- suppressWarnings(as.numeric(values))
  values <- values[is.finite(values)]
  if (length(values) == 0) fallback else values[[1]]
}

derive_spacing_density <- function(spacing, density, area_ha, total_trees) {
  if (!is.finite(density) && is.finite(area_ha) && area_ha > 0 && is.finite(total_trees)) {
    density <- total_trees / area_ha
  }
  if (!is.finite(spacing) && is.finite(density) && density > 0) {
    spacing <- sqrt(10000 / density)
  }
  list(spacing = spacing, density = density)
}

fill_missing_metrics <- function(metrics, fallback) {
  for (field in c(
    "biodiversity", "resilience", "water_retention", "air_quality",
    "average_biodiversity", "average_resilience"
  )) {
    if (!is.finite(metrics[[field]])) metrics[[field]] <- fallback[[field]]
  }
  metrics
}

resolve_webapp_metrics <- function(parsed, mode, years, latitude, total_trees,
                                   precipitation, temperature) {
  if (mode == "clear-cutting") {
    # The CSV stores planting results. Water and air depend on location and
    # stand size, so they can be recalculated. Species base scores are absent,
    # so biodiversity and resilience are left unset.
    recalculated <- calculate_environmental_metrics(
      mode = mode,
      years = years,
      latitude = latitude,
      total_trees = total_trees,
      biodiversity_base = NA_real_,
      resilience_base = NA_real_,
      precipitation = precipitation,
      temperature = temperature
    )
    return(list(
      metrics = recalculated,
      note = paste(
        "Biodiversity and resilience from the web CSV are planting results.",
        "They are omitted in clear-cutting mode because the export has no species base scores.",
        "Water retention and air quality are recalculated for clear-cutting."
      )
    ))
  }

  metrics <- list(
    biodiversity = parsed$biodiversity,
    resilience = parsed$resilience,
    water_retention = parsed$water_retention,
    air_quality = parsed$air_quality,
    average_biodiversity = parsed$average_biodiversity,
    average_resilience = parsed$average_resilience
  )
  if (!all(vapply(metrics, is.finite, logical(1)))) {
    fallback <- calculate_environmental_metrics(
      mode = mode,
      years = years,
      latitude = latitude,
      total_trees = total_trees,
      biodiversity_base = if (is.finite(parsed$biodiversity)) parsed$biodiversity else 4.5,
      resilience_base = if (is.finite(parsed$resilience)) parsed$resilience else 4.5,
      precipitation = precipitation,
      temperature = temperature
    )
    # Exported biodiversity is already the final score. Use the fallback only
    # to fill blanks, and do not treat that final score as a species base.
    if (is.finite(parsed$biodiversity)) fallback$biodiversity <- parsed$biodiversity
    if (is.finite(parsed$resilience)) fallback$resilience <- parsed$resilience
    if (!is.finite(parsed$average_biodiversity) && is.finite(fallback$biodiversity)) {
      fallback$average_biodiversity <- fallback$biodiversity * mean_biodiversity_growth_factor(years)
    }
    if (!is.finite(parsed$average_resilience) && is.finite(fallback$resilience)) {
      fallback$average_resilience <- fallback$resilience * mean_biodiversity_growth_factor(years)
    }
    metrics <- fill_missing_metrics(metrics, fallback)
  }
  list(metrics = metrics, note = NULL)
}

build_webapp_impact <- function(parsed, mode, tree_age) {
  mode <- require_mode(mode)
  years <- require_simulation_years(parsed$simulation_years)
  if (mode == "clear-cutting") tree_age <- require_tree_age(tree_age)

  rates <- parsed$tree_data$carbon_per_tree
  notes <- character(0)
  if (parsed$rate_count < parsed$name_count) {
    stop(sprintf(
      "Found %s tree names but only %s carbon rates. Each species needs a mature kg CO2/year value.",
      format_count(parsed$name_count),
      format_count(parsed$rate_count)
    ))
  }
  if (parsed$rate_count > parsed$name_count) {
    notes <- c(notes, sprintf(
      "Found %s carbon rates for %s tree names. Extra rates were ignored.",
      format_count(parsed$rate_count),
      format_count(parsed$name_count)
    ))
  }
  if (any(!is.finite(rates))) {
    stop("Tree carbon rates must be numeric kg CO2/year per tree.")
  }

  weight_info <- species_weights(parsed$tree_data$percentage)
  weights <- weight_info$weights
  total_trees <- parsed$total_trees
  area_ha <- parsed$area_ha
  if (!is.finite(total_trees) && is.finite(area_ha) && is.finite(parsed$density)) {
    total_trees <- round(area_ha * parsed$density)
  }
  if (!is.finite(total_trees) || total_trees < 0) {
    stop("total_trees must be a non-negative number.")
  }

  soil_carbon <- parsed$soil_carbon
  mature_rate_per_tree <- sum(rates * weights)
  if (is.finite(soil_carbon)) {
    mature_rate_per_tree <- mature_rate_per_tree + soil_carbon * SOIL_CARBON_MODIFIER
  }
  mature_annual_total <- mature_rate_per_tree * total_trees
  carbon <- stand_carbon(mature_annual_total, years, mode, tree_age)

  per_tree_rate <- rates
  if (is.finite(soil_carbon)) per_tree_rate <- per_tree_rate + soil_carbon * SOIL_CARBON_MODIFIER
  counts <- allocate_integer_counts(total_trees, weights)
  species_kg <- vapply(seq_along(counts), function(i) {
    stand_carbon(per_tree_rate[i] * counts[i], years, mode, tree_age)$total
  }, numeric(1))
  if (length(species_kg) > 0) {
    residual <- carbon$total - sum(species_kg)
    if (is.finite(residual) && abs(residual) > 1e-6) {
      idx <- which.max(abs(species_kg))
      species_kg[idx] <- species_kg[idx] + residual
    }
  }

  spacing_density <- derive_spacing_density(parsed$spacing, parsed$density, area_ha, total_trees)
  metrics_info <- resolve_webapp_metrics(
    parsed, mode, years, parsed$latitude, total_trees, parsed$precipitation, parsed$temperature
  )

  if (parsed$n_rows > 1) {
    notes <- c(notes, sprintf(
      "The CSV has %s data rows. This report uses the first row.",
      format_count(parsed$n_rows)
    ))
  }
  if (weight_info$equal_split) {
    notes <- c(notes, "Species percentages are missing or do not sum to 100, so each species gets an equal share.")
  }
  if (!is.null(metrics_info$note)) notes <- c(notes, metrics_info$note)

  list(
    land_data = data.frame(
      land_id = paste0("Species_", seq_along(counts)),
      tree_type = parsed$tree_data$name,
      scientific_name = parsed$tree_data$scientific_name,
      percentage = round(weights * 100, 4),
      carbon_per_tree = rates,
      trees = counts,
      area_ha = if (is.finite(area_ha)) area_ha * weights else NA_real_,
      co2_impact_kg = species_kg,
      stringsAsFactors = FALSE
    ),
    simulation_years = years,
    latitude = parsed$latitude,
    longitude = parsed$longitude,
    soil_carbon = soil_carbon,
    soil_ph = parsed$soil_ph,
    temperature = parsed$temperature,
    precipitation = parsed$precipitation,
    area_ha = area_ha,
    total_trees = total_trees,
    spacing = spacing_density$spacing,
    density = spacing_density$density,
    mature_annual_total = mature_annual_total,
    total_carbon = carbon$total,
    annual_carbon = carbon$annual,
    immediate_release = carbon$immediate,
    lost_future = carbon$lost_future,
    metrics = metrics_info$metrics,
    notes = notes,
    equal_split = weight_info$equal_split
  )
}

build_plot_impact <- function(land_data, mode, tree_age, simulation_years, latitude, longitude,
                              soil_carbon, soil_ph, temperature, precipitation) {
  mode <- require_mode(mode)
  simulation_years <- require_simulation_years(simulation_years)
  if (mode == "clear-cutting") tree_age <- require_tree_age(tree_age)
  land_data <- as.data.frame(land_data, stringsAsFactors = FALSE)

  if (!"area_ha" %in% names(land_data)) stop("Plot data needs area_ha.")
  if (!"carbon_per_tree" %in% names(land_data)) {
    stop("Plot data needs carbon_per_tree (mature kg CO2/year/tree).")
  }
  if (!"trees_per_ha" %in% names(land_data)) land_data$trees_per_ha <- 625
  if (any(!is.finite(land_data$area_ha)) || any(land_data$area_ha < 0)) {
    stop("area_ha must be a non-negative number for every plot.")
  }
  if (any(!is.finite(land_data$trees_per_ha)) || any(land_data$trees_per_ha < 0)) {
    stop("trees_per_ha must be a non-negative number for every plot.")
  }
  if (any(!is.finite(land_data$carbon_per_tree))) {
    stop("carbon_per_tree must be numeric kg CO2/year per tree.")
  }

  land_data$trees <- as.integer(round(land_data$area_ha * land_data$trees_per_ha))
  rate_with_soil <- land_data$carbon_per_tree
  if (is.finite(soil_carbon)) {
    rate_with_soil <- rate_with_soil + soil_carbon * SOIL_CARBON_MODIFIER
  }

  n <- nrow(land_data)
  totals <- numeric(n)
  immediates <- numeric(n)
  losts <- numeric(n)
  matures <- numeric(n)
  for (i in seq_len(n)) {
    carbon <- stand_carbon(rate_with_soil[i] * land_data$trees[i], simulation_years, mode, tree_age)
    totals[i] <- carbon$total
    immediates[i] <- carbon$immediate
    losts[i] <- carbon$lost_future
    matures[i] <- carbon$mature_annual
  }
  land_data$co2_impact_kg <- totals

  area_ha <- sum(land_data$area_ha)
  total_trees <- sum(land_data$trees)
  spacing_density <- derive_spacing_density(NA_real_, NA_real_, area_ha, total_trees)

  bio_scores <- if ("biodiversity_score" %in% names(land_data)) {
    land_data$biodiversity_score
  } else {
    rep(4, n)
  }
  res_scores <- if ("resilience_score" %in% names(land_data)) {
    land_data$resilience_score
  } else {
    rep(4, n)
  }
  metrics <- calculate_environmental_metrics(
    mode = mode,
    years = simulation_years,
    latitude = latitude,
    total_trees = total_trees,
    biodiversity_base = weighted_mean(bio_scores, land_data$trees),
    resilience_base = weighted_mean(res_scores, land_data$trees),
    precipitation = precipitation,
    temperature = temperature
  )

  list(
    land_data = land_data,
    simulation_years = simulation_years,
    latitude = latitude,
    longitude = longitude,
    soil_carbon = soil_carbon,
    soil_ph = soil_ph,
    temperature = temperature,
    precipitation = precipitation,
    area_ha = area_ha,
    total_trees = total_trees,
    spacing = spacing_density$spacing,
    density = spacing_density$density,
    mature_annual_total = sum(matures),
    total_carbon = sum(totals),
    annual_carbon = sum(totals) / simulation_years,
    immediate_release = if (mode == "clear-cutting") sum(immediates) else NA_real_,
    lost_future = if (mode == "clear-cutting") sum(losts) else NA_real_,
    metrics = metrics,
    notes = character(0),
    equal_split = FALSE
  )
}

describe_carbon_crosscheck <- function(export_total, export_annual, calculated_total, mature_annual) {
  lines <- character(0)
  if (is.finite(export_total) && is.finite(calculated_total)) {
    if (abs(export_total - calculated_total) < 1) {
      lines <- c(lines, "The CSV export total matches the growth-curve total.")
    } else {
      lines <- c(lines, sprintf(
        "Growth-curve total: %s kg CO2. CSV export total: %s kg CO2 (difference %s). This report uses the growth-curve total.",
        format_kg(calculated_total),
        format_kg(export_total),
        paste(format_kg(calculated_total - export_total), "kg CO2")
      ))
    }
  }
  if (is.finite(export_annual) && is.finite(mature_annual)) {
    if (abs(export_annual - mature_annual) < 1) {
      lines <- c(lines, "The CSV annual carbon value matches the mature annual rate. The period average is total carbon divided by years.")
    } else {
      lines <- c(lines, sprintf(
        "Mature annual rate: %s kg CO2/year. CSV annual carbon value: %s kg CO2/year.",
        format_kg(mature_annual),
        format_kg(export_annual)
      ))
    }
  }
  lines
}

utc_timestamp <- function(time = Sys.time()) {
  format(time, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
}

real_world_comparisons <- function(total_carbon) {
  magnitude <- abs(total_carbon)
  list(
    car_years = magnitude / CAR_EMISSIONS_PER_YEAR,
    flights = magnitude / FLIGHT_NY_LONDON,
    household_years = magnitude / HOUSEHOLD_ELECTRICITY_PER_YEAR
  )
}
