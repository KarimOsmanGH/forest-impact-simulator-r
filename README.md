# Forest Impact Simulator - R Version

R Markdown companion to the [Forest Impact Simulator](https://forest-impact-simulator.vercel.app/) web app.

## About

Simulates forest carbon impacts, biodiversity, resilience, water retention, and air quality for planting and clear-cutting — using the **same growth curves and modifiers** as the TypeScript web app.

## Features

- **Planting mode**: Cumulative carbon with realistic year-by-year growth factors (5% → 100% of mature rate)
- **Clear-cutting mode**: Immediate release (lifetime stored carbon) + lost future sequestration
- **Web app CSV import**: Reads the single-row export from the live site
- **Plot CSV / manual input**: Per-plot analysis when not using a web export
- **Visualizations**: CO₂ bars, environmental metrics, growth-curve projection
- **Exports**: Processed CSV + web-app-compatible JSON

## Quick Start

1. Install packages:
```r
install.packages(c("ggplot2", "jsonlite"))
```

2. Optional: run a simulation on the [web app](https://forest-impact-simulator.vercel.app/) and download CSV, or use the included `sample-forest-planting-data.csv`.

3. Open `forest-impact-simulator.Rmd` in RStudio and run all chunks.

4. Check `output/` for CSV and JSON results.

## Data Formats

### Web app CSV (recommended)

Single header + one data row — produced by **Export → CSV** in the web app. Columns include:

```
timestamp, simulator_version, simulation_years, latitude, longitude,
region_north, region_south, region_east, region_west,
soil_carbon_g_kg, soil_ph, soil_texture, temperature_c, precipitation_mm,
annual_carbon_sequestration_kg_co2_year, total_carbon_kg_co2,
biodiversity_impact, forest_resilience, water_retention_percent,
air_quality_improvement_percent, average_biodiversity, average_resilience,
area_hectares, total_trees, spacing_meters, density_trees_hectare,
years_to_complete, trees_per_season,
tree_names, tree_scientific_names, tree_carbon_rates_kg_co2_year, tree_percentages
```

Multiple species are semicolon-separated in the tree columns (e.g. `Oak;Pine`).

See also [`doc/examples/csv_usage_examples.md`](https://github.com/karimogit/Forest-Impact-Simulator/blob/main/doc/examples/csv_usage_examples.md) in the TypeScript repo.

### Plot CSV (optional)

One row per plot:

| Column | Required | Description |
|--------|----------|-------------|
| `land_id` / `plot_id` | Yes | Plot identifier |
| `area_ha` | Yes | Area in hectares |
| `tree_type` | Yes | Species name |
| `carbon_per_tree` | Yes | Mature kg CO₂/year **per tree** |
| `trees_per_ha` | No | Default 625 |
| `biodiversity_score` | No | 0–5 species base. Default 4 |
| `resilience_score` | No | 0–5 species base. Default 4 |
| `latitude`, `longitude`, `simulation_years` | No | Shared across rows |
| `soil_carbon`, `temperature`, `precipitation` | No | Environmental inputs |

Save as `sample-forest-plot-data.csv` or replace the sample file.

### Manual input

Edit the `manual_land_data` / `manual_location` frames in the notebook when no CSV is present.

## Calculations (aligned with web app)

**Planting growth factors:** Year 1: 5%, 2: 15%, 3: 30%, 4: 50%, 5: 70%, 6–10: 80%, 11–20: 90%, 21+: 100%. Year 20 is still 90%.

**Reported carbon** is always recalculated from that curve. A web-app CSV `total_carbon_kg_co2` is printed as a cross-check. `annual_carbon_sequestration_kg_co2_year` is the mature annual rate; the period average is the growth-curve total divided by the number of years.

**Clear-cutting:** Sum of age-based sequestration from year 1…`tree_age` (carbon stored in the current stand) plus lost future sequestration over the simulation period.

**Soil modifier:** `+ soil_carbon_g_kg × 0.1` kg CO₂/year added to the per-tree mature rate.

**Species mix:** percentages are used when they sum to 100 (within 0.01). Otherwise each species gets an equal share, and tree counts are whole numbers that still add up to the stand.

**Biodiversity / resilience:** species base, plus a time bonus capped at ±1 (0.05 and 0.03 per year), plus a forest-size bonus capped at ±1 (`log10(trees) × 0.2`).

**Water / air:** latitude fallback, or the climate base when precipitation (and temperature, for air) is present, plus the annual change and a size bonus. Water and planting air are capped at 95%. Clear-cutting air can fall to -80%.

**Comparisons:** Car (~4,600 kg CO₂/year), NY–London flight (~986 kg), US household electricity (~7,500 kg/year).

Run the calculation checks with:

```bash
Rscript tests/test_impact.R
```

## Usage

```r
mode <- "planting"   # or "clear-cutting"
tree_age <- 20       # clear-cutting only
```

## Related Projects

- **TypeScript / Web**: [Forest-Impact-Simulator](https://github.com/karimogit/Forest-Impact-Simulator)
- **Python**: [Forest-Impact-Simulator-Python](https://github.com/karimogit/Forest-Impact-Simulator-Python)
- **Live app**: [forest-impact-simulator.vercel.app](https://forest-impact-simulator.vercel.app/)

## License

MIT — see [LICENSE](LICENSE).
