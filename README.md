# NSPIRE Simulation Engine

This repository contains an Operations Research prototype designed to model HUD NSPIRE inspections and the preceding operational workflows required to prepare for them. The framework uses Monte Carlo simulations and Directed Acyclic Graphs (DAGs) to quantify operational risk, schedule compression, post-prep decay, and spatial heterogeneity in property maintenance.

## Documentation & Presentation

- **Operational Slide Deck:** [View Slides (HTML)](https://joelrmath.github.io/nspiresim/slides/nspiresim_slides.html) | [Source](slides/nspiresim_slides.qmd)  
  RevealJS presentation translating the five sensitivity studies into visuals and planning rules for property management teams.
- **Technical Report:** [View Report (HTML)](https://joelrmath.github.io/spiresim/vignettes/report.html) | [Source](vignettes/report.qmd)  
  Full documentation of the mathematical framework, DAG structure, simulation parameters, and sensitivity analysis.

## Architecture

The simulation engine is built in **R** using formal **S4 class structures**, decoupling core simulation logic from external configuration files:

- **`InspectionDAG`**: Parses and enforces topological sorting and task prerequisites across maintenance workflows.
- **`InspectionSimulation`**: S4 environment class validating and caching the task DAG, unit floor plans, building mix, and YAML operational constraints.
- **`SimulationEngine`**: Generates spatially heterogeneous unit defects, samples Beta-PERT repair durations, and schedules work with context-aware intra- and inter-unit transit friction, overtime, and backlog limits.
- **`ScoringEngine`**: Applies internal pre-inspection audit catch rates, post-prep stochastic defect decay, HUD unit sampling, and external deduction-weight tables.
- **`MonteCarloWrapper`**: Executes large-scale independent simulation replications to estimate score distributions, failure probabilities, and downside risk metrics such as Tail Drop ($\tau$).

## Repository Structure

Operational assumptions and scoring weights live outside the simulation code, allowing the framework to be configured for different floor plans, crew profiles, or inspection protocols.

- `R/`: Core S4 class definitions and simulation modules (`InspectionDAG.R`, `InspectionSimulation.R`, `SimulationEngine.R`, `ScoringEngine.R`, `MonteCarloWrapper.R`).
- `inst/extdata/`: External configuration tables.
  - `tasks_config.csv`: Baseline defect rates, Beta-PERT duration parameters, material costs, and DAG dependencies.
  - `scoring_config.csv`: Modular point deduction weights by severity and scoring protocol.
  - `floorplans_config.csv`: Inspectable physical item counts mapped by unit type.
- `vignettes/`: Technical report and scenario configuration.
  - `report.qmd`: Primary Quarto source file for the technical analysis.
  - `scenario1.yml`: Operational parameters (staffing, overtime limits, transit friction, audit coverage).
- `slides/`: RevealJS presentation deck.
  - `nspiresim_slides.qmd`: Quarto source for the operational summary slides.
  - `custom.scss`: Custom slide layout and theme styling.

## Usage and Reproduction

To run the simulation pipeline and render the report or slide deck:

1. Ensure **R** and **Quarto** are installed.
2. Install the required R packages (e.g., `igraph`, `visNetwork`, `DT`, `yaml`, `dplyr`, `ggplot2`, `scales`, `here`).
3. Render the technical report and/or slide deck via the command line or your IDE:

```bash
# Render the full technical report
quarto render vignettes/report.qmd

# Render the RevealJS slide deck
quarto render slides/nspiresim_slides.qmd
```

## License

[MIT License](LICENSE)