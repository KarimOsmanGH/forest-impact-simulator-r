# Calculation checks for R/impact.R. Run from anywhere:
#   Rscript tests/test_impact.R

args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
if (length(file_arg) == 1) {
  root <- dirname(dirname(normalizePath(sub("^--file=", "", file_arg))))
  setwd(root)
}

source("R/impact.R")

failures <- character(0)
checks <- 0

expect <- function(condition, message) {
  checks <<- checks + 1
  if (!isTRUE(condition)) failures <<- c(failures, message)
}

expect_close <- function(actual, expected, message, tolerance = 1e-6) {
  expect(is.finite(actual) && abs(actual - expected) <= tolerance, paste0(
    message, " (actual ", actual, ", expected ", expected, ")"
  ))
}

expect(get_planting_growth_factor(1) == 0.05, "year 1 factor")
expect(get_planting_growth_factor(5) == 0.70, "year 5 factor")
expect(get_planting_growth_factor(8) == 0.80, "year 8 factor")
expect(get_planting_growth_factor(15) == 0.90, "year 15 factor")
expect(get_planting_growth_factor(20) == 0.90, "year 20 stays in the 11-20 band")
expect(get_planting_growth_factor(21) == 1, "year 21 is mature")
expect(get_planting_growth_factor(50) == 1, "year 50 is mature")

factor_sum <- sum(vapply(seq_len(50), get_planting_growth_factor, numeric(1)))
expect_close(factor_sum, 44.70, "50-year planting factor sum", 1e-9)

sample_mature <- 69632 * 22
sample_total <- calculate_cumulative_carbon(sample_mature, 50)
expect_close(sample_total, sample_mature * 44.70, "sample oak cumulative carbon", 1e-4)

curve <- yearly_planting_curve(sample_mature, 50)
expect_close(tail(curve$cumulative, 1), sample_total, "growth curve ends at the cumulative total", 1e-4)

cc <- calculate_clear_cutting_carbon(22, 20, 10)
expect(cc$immediate > 0 && cc$lost_future > 0, "clear-cutting components are positive")
expect_close(cc$total, cc$immediate + cc$lost_future, "clear-cutting total adds its parts", 1e-9)
expect_close(cc$immediate, 348.7, "20-year oak stored carbon per tree", 1e-6)
expect_close(cc$lost_future, 198, "10 years of lost future sequestration per oak", 1e-6)

expect(identical(split_semicolon("Oak;Pine;"), c("Oak", "Pine")), "trailing semicolon is dropped")
expect(identical(split_semicolon("Oak;;Pine"), c("Oak", "Pine")), "empty species token is dropped")
expect(identical(pad_vector(c("Quercus"), 2, NA_character_), c("Quercus", NA_character_)),
       "short scientific names are padded, not replaced")

weights <- species_weights(c(60, 60))
expect(isTRUE(weights$equal_split), "percentages that miss 100 use an equal split")
expect_close(weights$weights[[1]], 0.5, "equal split weight", 1e-9)
valid <- species_weights(c(25, 75))
expect(!valid$equal_split, "percentages that sum to 100 are kept")
expect_close(valid$weights[[2]], 0.75, "75% share", 1e-9)

expect(sum(allocate_integer_counts(10, c(1, 1, 1))) == 10, "10 trees across 3 species sum to 10")
expect(sum(allocate_integer_counts(5, c(1, 1))) == 5, "odd tree count still sums to the total")
expect(identical(allocate_integer_counts(69632, 1), 69632L), "single species keeps every tree")

parsed <- parse_webapp_csv("sample-forest-planting-data.csv")
expect(identical(parsed$tree_data$name, "Oak"), "sample species")
expect_close(parsed$total_trees, 69632, "sample tree count", 1e-9)
expect_close(parsed$annual_carbon, 1531904, "sample export annual is the mature rate", 1e-6)
expect(parsed$total_carbon < sample_total - 1, "included export total is below the growth curve")

planting <- build_webapp_impact(parsed, mode = "planting", tree_age = 20)
expect_close(planting$total_carbon, sample_total, "web export is recalculated with the growth curve", 1e-3)
expect_close(planting$annual_carbon, sample_total / 50, "period average is total divided by years", 1e-3)
expect_close(planting$mature_annual_total, sample_mature, "mature annual rate", 1e-4)
expect_close(sum(planting$land_data$co2_impact_kg), planting$total_carbon, "species bars sum to the total", 1e-4)
expect_close(sum(planting$land_data$trees), parsed$total_trees, "allocated trees sum to the stand", 1e-9)
expect_close(planting$metrics$biodiversity, 5, "exported biodiversity is kept", 1e-9)
expect_close(planting$metrics$water_retention, 95, "exported water retention is kept", 1e-9)
expect_close(planting$metrics$air_quality, 95, "exported air quality is kept", 1e-9)

crosscheck <- describe_carbon_crosscheck(
  parsed$total_carbon, parsed$annual_carbon, planting$total_carbon, planting$mature_annual_total
)
expect(any(grepl("growth-curve total", crosscheck, ignore.case = TRUE)), "cross-check names the growth-curve total")
expect(any(grepl("mature annual rate", crosscheck, ignore.case = TRUE)), "cross-check identifies the mature rate")

metrics <- calculate_environmental_metrics(
  mode = "planting", years = 50, latitude = 52.54243289988875, total_trees = 69632,
  biodiversity_base = 5, resilience_base = 4, precipitation = NA_real_, temperature = 21
)
expect_close(metrics$biodiversity, 5, "oak biodiversity reaches the cap", 1e-9)
expect_close(metrics$resilience, 5, "oak resilience reaches the cap", 1e-9)
expect_close(metrics$water_retention, 95, "planting water retention cap", 1e-6)
expect_close(metrics$air_quality, 95, "planting air quality cap", 1e-6)
expect_close(metrics$average_biodiversity, 4.495, "biodiversity growth-curve average", 1e-9)

short <- calculate_environmental_metrics(
  mode = "planting", years = 5, latitude = 50, total_trees = 100,
  biodiversity_base = 4, resilience_base = 4, precipitation = NA_real_, temperature = NA_real_
)
expect_close(short$biodiversity, 4.65, "time bonus is not capped early and size bonus is included", 1e-9)

climate <- calculate_environmental_metrics(
  mode = "planting", years = 1, latitude = 52.5, total_trees = 100,
  biodiversity_base = 4, resilience_base = 4, precipitation = 800, temperature = 21
)
expect_close(climate$water_retention, 79.3, "precipitation sets the water base when it is known", 1e-9)
expect_close(climate$air_quality, 71.7, "temperature and precipitation set the air base", 1e-9)

clearing <- build_webapp_impact(parsed, mode = "clear-cutting", tree_age = 20)
expect(clearing$total_carbon < 0, "clear-cutting total is signed as a loss")
expect(is.finite(clearing$immediate_release) && clearing$immediate_release > 0, "stored carbon is reported")
expect_close(
  clearing$immediate_release + clearing$lost_future,
  abs(clearing$total_carbon),
  "clear-cutting breakdown matches the total",
  1e-3
)
expect_close(sum(clearing$land_data$co2_impact_kg), clearing$total_carbon, "clear-cutting species bars sum to the total", 1e-3)
expect(is.na(clearing$metrics$biodiversity), "planting biodiversity is not reused for clear-cutting")
expect(clearing$metrics$air_quality < 0, "clear-cutting air quality is negative")
expect(clearing$metrics$air_quality >= -80, "clear-cutting air quality stays within the floor")
expect_close(clearing$metrics$water_retention, 35.471573391961854, "clear-cutting water retention", 1e-6)

manual <- data.frame(
  land_id = c("Plot_001", "Plot_002", "Plot_003"),
  area_ha = c(0.1, 0.15, 0.2),
  tree_type = c("Oak", "Pine", "Mixed"),
  carbon_per_tree = c(22, 18.5, 20),
  trees_per_ha = c(625, 625, 625),
  biodiversity_score = c(4.5, 4.2, 4.8),
  resilience_score = c(4.3, 4.0, 4.6),
  stringsAsFactors = FALSE
)
manual_result <- build_plot_impact(
  manual, mode = "planting", tree_age = 20, simulation_years = 50,
  latitude = 50.56956736416948, longitude = 28.16,
  soil_carbon = NA_real_, soil_ph = NA_real_, temperature = 15, precipitation = NA_real_
)
expect(sum(manual_result$land_data$trees) == 281, "manual plots allocate 281 trees")
expect_close(manual_result$metrics$water_retention, 94.89741263981016, "manual water includes the size bonus", 1e-6)
expect_close(
  tail(yearly_planting_curve(manual_result$mature_annual_total, 50)$cumulative, 1),
  manual_result$total_carbon,
  "manual growth curve matches the plot total",
  1e-4
)

manual_clear <- build_plot_impact(
  manual, mode = "clear-cutting", tree_age = 20, simulation_years = 10,
  latitude = 50.57, longitude = 28.16,
  soil_carbon = NA_real_, soil_ph = NA_real_, temperature = 15, precipitation = NA_real_
)
expect(is.finite(manual_clear$immediate_release) && is.finite(manual_clear$lost_future),
       "plot clear-cutting reports both carbon components")
expect_close(
  manual_clear$immediate_release + manual_clear$lost_future,
  abs(manual_clear$total_carbon),
  "plot clear-cutting components add up",
  1e-4
)

tmp <- tempfile(fileext = ".csv")
write.csv(data.frame(
  timestamp = "t",
  tree_names = "Oak;Pine;",
  tree_scientific_names = "Quercus robur",
  tree_carbon_rates_kg_co2_year = "22;18;99",
  tree_percentages = "60;60",
  simulation_years = 1,
  latitude = 10,
  longitude = 10,
  area_hectares = 1,
  total_trees = 10,
  spacing_meters = "",
  density_trees_hectare = "",
  soil_carbon_g_kg = 10,
  soil_ph = "",
  temperature_c = "",
  precipitation_mm = "",
  annual_carbon_sequestration_kg_co2_year = "",
  total_carbon_kg_co2 = "",
  biodiversity_impact = "",
  forest_resilience = "",
  water_retention_percent = "",
  air_quality_improvement_percent = "",
  average_biodiversity = "",
  average_resilience = "",
  stringsAsFactors = FALSE
), tmp, row.names = FALSE)
mixed <- parse_webapp_csv(tmp)
expect(identical(mixed$tree_data$name, c("Oak", "Pine")), "mixed names drop the trailing semicolon")
expect(is.na(mixed$tree_data$scientific_name[[2]]), "missing scientific name stays NA")
expect(identical(detect_csv_format(tmp), "webapp"), "minimal export is detected as webapp")
mixed_impact <- build_webapp_impact(mixed, mode = "planting", tree_age = 20)
expect(isTRUE(mixed_impact$equal_split), "60/60 is an equal split")
expect_close(mixed_impact$total_carbon, 10.5, "soil modifier and equal split for a 1-year mix", 1e-8)
expect_close(sum(mixed_impact$land_data$trees), 10, "mixed stand keeps 10 trees", 1e-9)
expect_close(sum(mixed_impact$land_data$co2_impact_kg), 10.5, "mixed species bars sum to the total", 1e-8)
expect(any(grepl("equal share", mixed_impact$notes)), "equal-split note is reported")
expect(any(grepl("Extra rates", mixed_impact$notes)), "extra carbon rate is reported")
expect_close(mixed_impact$metrics$biodiversity, 4.75, "missing biodiversity is filled from the base score", 1e-9)
expect(is.finite(mixed_impact$spacing) && is.finite(mixed_impact$density), "spacing and density are derived when omitted")
unlink(tmp)

odd <- data.frame(
  timestamp = "t", tree_names = "Oak;Pine;Birch",
  tree_carbon_rates_kg_co2_year = "22;18;15", tree_percentages = "34;33;33",
  simulation_years = 1, latitude = 0, longitude = 0, area_hectares = 1,
  total_trees = 10, stringsAsFactors = FALSE
)
odd_path <- tempfile(fileext = ".csv")
write.csv(odd, odd_path, row.names = FALSE)
odd_impact <- build_webapp_impact(parse_webapp_csv(odd_path), mode = "planting", tree_age = 1)
expect(sum(odd_impact$land_data$trees) == 10, "largest remainder distributes the leftover tree")
expect_close(sum(odd_impact$land_data$co2_impact_kg), odd_impact$total_carbon, "residual carbon is assigned back to the bars", 1e-8)
unlink(odd_path)

stamp <- utc_timestamp(as.POSIXct("2026-01-02 03:04:05", tz = "UTC"))
expect(grepl("^2026-01-02T03:04:05(\\.000)?Z$", stamp), paste("UTC timestamp, got", stamp))
expect(!grepl("\\+00", stamp), "timestamp does not use a numeric offset")

if (requireNamespace("jsonlite", quietly = TRUE)) {
  tmp_json <- tempfile(fileext = ".json")
  jsonlite::write_json(
    list(latitude = 52.54243289988875, totalCarbon = 68476108.8),
    tmp_json,
    auto_unbox = TRUE,
    digits = NA
  )
  roundtrip <- jsonlite::fromJSON(tmp_json)
  expect_close(roundtrip$latitude, 52.54243289988875, "JSON keeps full coordinate precision", 1e-12)
  expect_close(roundtrip$totalCarbon, 68476108.8, "JSON keeps carbon precision", 1e-6)
  unlink(tmp_json)
}

rmd <- readLines("forest-impact-simulator.Rmd")
expect(!any(grepl("library\\(plotly\\)", rmd)), "notebook does not load unused plotly")
expect(any(grepl('source\\(impact_script\\)', rmd)), "notebook sources the impact formulas")

if (length(failures) > 0) {
  cat(sprintf("FAILED %s of %s checks:\n", length(failures), checks))
  cat(paste0("- ", failures, collapse = "\n"), "\n")
  quit(status = 1)
}

cat(sprintf("All %s checks passed.\n", checks))
