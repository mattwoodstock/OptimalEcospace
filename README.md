# OptimalEcospace

OptimalEcospace turns the Ecospace console (Ecopath with Ecosim) into an optimisation tool for artificial-reef management. It places, removes or adds artificial structures in the habitat maps of a spatial ecosystem model, runs Ecospace for each layout, and scores every scenario against the status quo using the outcomes managers care about: the biomass and catch of each federally managed reef fish, community biodiversity, a penalty for invasive lionfish, and fishery revenue. The model included here covers the northern Gulf of Mexico (NGoM) shelf west of Panama City, Florida.

The code needs three things: (1) an Ecospace model, (2) the Ecospace console (`EwEClientConsole.exe`, Windows), and (3) manager preferences that constrain where, how much and what kind of structure is allowed. The **Live Solver**, an app that runs in a web browser, wraps all three, so people who are not modellers can run and compare scenarios.

<p align="center">
  <img src="./Inputs/NGoM/NGoM_1min_Bathymetry_Map.png" width="80%" alt="Bathymetry map of the model domain"><br>
  <i><b>Figure 1.</b> Bathymetry of the model domain at 1 arc-minute resolution.</i>
</p>

<p align="center">
  <img src="./R/Figures/Ecospace-seabed-types.png" width="80%" alt="Seabed types in the model"><br>
  <i><b>Figure 2.</b> Initial seabed types embedded in the model (gravel, mud, rock and sand habitat layers).</i>
</p>

<p align="center">
  <img src="./docs/images/status_quo_reef_cover.png" width="80%" alt="Existing artificial-structure cover on NOAA bathymetry"><br>
  <i><b>Figure 3.</b> Existing artificial-structure cover in Florida waters, the status quo every scenario is compared with, on 1 arc-minute NOAA bathymetry (marmap). Each 4.2 km cell is shaded by the share of its area within 500 m of an artificial structure in the Florida Fish and Wildlife Conservation Commission artificial reef deployments (<code>Inputs/reeflocations.csv</code>).</i>
</p>

## How it works

1. **Habitat maps.** Ecospace reads one artificial-structure layer and four natural seabed layers (gravel, mud, rock, sand) as the share of each cell occupied by that habitat. Existing reefs come from mapped deployments: each structure covers a 500 m halo (overlapping halos are merged) plus its vertical side surface, from its recorded relief or, where none is recorded, a typical height for its type (modules, pyramids, vessels, piles of boulders or rubble, and so on).
2. **Scenarios.** A scenario adds concrete reef modules, removes existing structures, or both. Natural habitat makes room for new reef (reef + natural habitat ≤ 1), and removed structure returns to natural habitat. Budgets, module costs, batch discounts, depth limits, exclusion zones and many other constraints follow `structure_optimization.R`.
3. **Ecospace runs.** For every scenario the maps are written, Ecospace's spatial cache is cleared, and the console runs the model (30 years, reef effective from year 10). The original maps are always put back afterwards.
4. **Scoring.** Each objective is averaged over the last five model years and compared with the status quo run. The default objectives form five themes of equal total weight: stock status (biomass of the eight federally managed reef fish in the model), fishery yield (their catch), biodiversity (Shannon, Pielou evenness, Simpson), lionfish (lower is better) and fishery revenue. The weighted changes (each capped at ±100%) add up to a composite score. The solver also reports the Pareto front, the cost frontier, return on investment, and which grid cells keep appearing in the best and worst scenarios.

## Live Solver

To start it, download **[OptimalEcospace-LiveSolver.zip](https://github.com/mattwoodstock/OptimalEcospace/releases/download/live-solver/OptimalEcospace-LiveSolver.zip)**, unzip it, open `Start Live Solver.R` in RStudio and click **Source**. You need R; for real scenarios you also need the Ecospace console. Without the console, the app runs in test mode with made-up scores, so you can learn the interface. The full guide, written for readers who are not modellers, is in [`docs/LiveSolver_User_Guide.docx`](docs/LiveSolver_User_Guide.docx); technical details are in [R/LiveSolver/README.md](R/LiveSolver/README.md).

**Strategies**

| Strategy | What each scenario does |
|---|---|
| Install new structures | Draws a random budget and spends it on batches of reef modules in random eligible cells |
| Decommission existing structures | Removes a random set of existing structures (fully, or partially as with toppling) within a removal budget |
| Mixed | Both, with a shared or separate budget |
| Add a specific structure | Adds one structure at a known position, such as a scuttled ship, and compares it with the status quo (preset: SS United States) |

By default every session also runs the SS United States (500 m halo) right after the status quo, so the wreck can be compared with module layouts on the same scores and costs. Costs are all-in, from planning to deployment: $4,500 per prefabricated module (NW Florida reef projects, 2026 dollars) and $12.47 million for the SS United States.

**What you get**

- **Live tab:** status, progress, the best composite score, the best run's cost, and the best return on investment (score per $1 million). Below these are the score of every run, cost against score with the cost frontier, and maps of the best layout, the best-ROI layout and the run in progress.
- **Results tab:** each objective's change from the status quo for the top scenarios, and any scenario's map and outcomes. It also shows which cells are used by at least a chosen share of the top and bottom 10% of runs (blue and orange on one map), a more reliable guide for management than any single best layout.
- **Session folder:** every run's maps and Ecospace output, `optimization_results.csv`, the configuration, a log, the best and best-ROI maps, the cell-frequency maps, and (for single structures) `group_changes.csv`, the change in every functional group's biomass and catch.
- **Long sessions:** a session keeps running if the browser tab is closed; re-scoring with new objective weights works while it runs.

<p align="center">
  <img src="./docs/images/livesolver_live.png" width="90%" alt="Live Solver: live tab"><br>
  <i><b>Figure 4.</b> The Live solver tab after an 80-scenario installation session (test mode: made-up scores, shown for the interface only). Top row: status, progress, best composite score, its cost, and the best return on investment. Middle: composite score by run (red: best so far) and cost against score (red: cost frontier; green circle and dashed line: best return on investment). Bottom: the best layout, the best-ROI layout and the latest run; new reef cells are outlined in orange.</i>
</p>

<p align="center">
  <img src="./docs/images/livesolver_results.png" width="90%" alt="Live Solver: results tab"><br>
  <i><b>Figure 5.</b> The Results tab (test mode). Top: percent change of each objective from the status quo for the eight best scenarios, and the selected scenario's map and outcomes. Bottom: cells used by at least half of the top 10% (blue) and bottom 10% (orange) of runs.</i>
</p>

## Scenario: the SS United States

The ocean liner SS United States (1952; 302 m long, 31 m beam) was scuttled by Okaloosa County, Florida, on 11 November 2026, about 22 nmi southwest of Destin. It sits upright in about 55 m of water, with its upper decks about 18 m below the surface, and is now the largest artificial reef in the world. The Live Solver's **Add a specific structure** strategy has it as a preset. The wreck is one structure. Its habitat area is its footprint plus its vertical side surface (302 × 31 m and 37 m of relief: 9,362 m² of footprint and about 24,600 m² of sides), and its influence extends over a halo around the footprint: the distance at which fish perceive the structure. Fish use several senses to find prey and habitat, so the main run uses a 500 m halo, the radius of every existing reef in the model. Each sensitivity run uses the range of one sense, applied to every reef: a status quo with all existing reefs at that radius, then the wreck at the same radius, compared with that status quo.

| Run | Halo (wreck and every existing reef) | Sense and source | Reef cover in the wreck's cell: status quo -> with the wreck |
|---|---|---|---|
| Scenario 2 | 500 m | several senses combined (the model's reef radius) | 35.6% -> 40.3% |
| Sensitivity | 5 m | hearing via particle motion: below what most fish sense within a few metres of a reef (Kaplan & Mooney 2016) | 0.006% -> 0.25% |
| Sensitivity | 30 m | sight: fish density 16-fold lower 30 m from a large Gulf artificial reef (Boswell et al. 2010) | 0.15% -> 0.52% |
| Sensitivity | 1,000 m | hearing via sound pressure: reef choruses detectable hundreds to thousands of metres away | 81.0% -> 85.3% |

Outcomes cover more than red snapper. Each run reports the biomass and catch of the eight federally managed reef fish (greater amberjack, gag, red grouper, red snapper, gray snapper, lane snapper, gray triggerfish, vermilion snapper), fishery revenue, the change in every functional group, and community biodiversity (Shannon H′, Pielou evenness, Simpson 1 − D). Run all eight with `Rscript R/Scenarios/ss_united_states.R`. The results tables and figures go to `Outputs/NGoM/` and `docs/figures/`, and will be added here once the model has been run with the Ecospace console.

<p align="center">
  <img src="./docs/figures/ssus_map.png" width="95%" alt="SS United States location and halo radii"><br>
  <i><b>Figure 6.</b> (a) The SS United States among the existing artificial structures off northwest Florida, on 1 arc-minute NOAA bathymetry (marmap; isobaths at 20, 50, 100 and 200 m). (b) Its model cell with the hull drawn to scale and the 5, 30, 500 and 1,000 m halos, with the cell's reef cover under each (status quo at that radius -> with the wreck). Position: the county's proposed deployment site, 30°07.148′ N, 86°46.755′ W.</i>
</p>

<p align="center">
  <img src="./docs/images/livesolver_structure_preview.png" width="55%" alt="Single-structure preview"><br>
  <i><b>Figure 7.</b> Setup tab with the SS United States preset: the structure's cell, depth and the reef cover in its cell under each halo option (maps set to Florida only).</i>
</p>

## Data

- **Model:** `Model/NGoM/NGoM_forConsole.eweaccdb`, with its spatial-temporal configuration in `Inputs/NGoM/NGoMSTConfig.xml`. The pristine habitat maps are in `Inputs/NGoM/Initial Base Mapps/`.
- **Reef deployments:** FWC artificial reef deployments (`Inputs/reeflocations.csv`).
- **Bathymetry:** NOAA ETOPO at 1 arc-minute from `marmap::getNOAA.bathy(resolution = 1)` (`Inputs/NGoM/marmap_NGoM_1min_bathy.csv`, used for the figures).
- **Other existing structure:** where positions are not public, per-cell cover only (`Inputs/NGoM/Initial Base Mapps/structures_supplement_cover.asc`, built by `R/build_supplementary_reef_cover.R`). The underlying data stay in `Inputs/private/`, which git ignores, and are never committed or included in the download.
- **Model inputs and literature sources:** `docs/inputs_revised.xlsx`.

## Running scenarios as a team

`docs/crowdsource/` holds a factorial programme of 278 scenarios (installation, decommissioning, mixed and sensitivity runs), general rules for contributors, a tracker, and one configuration file per scenario that loads straight into the Live Solver.

## Repository layout

| Folder | Contents |
|---|---|
| `Model/` | Ecospace models, one folder per region |
| `Inputs/` | Habitat maps, spatial-temporal configuration, command-file template and reef locations, per region |
| `R/LiveSolver/` | The Live Solver app and engine, package builder and checks |
| `R/Scenarios/` | Scripted scenarios (SS United States) and publication maps on marmap bathymetry |
| `R/` | Original optimisation scripts (`structure_optimization.R`) and data preparation |
| `docs/` | User guide, model inputs review, crowdsourcing programme, figures and images |
| `Outputs/` | Session results (not tracked) |
