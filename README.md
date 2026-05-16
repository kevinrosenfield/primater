# primater – Agent-Based Modeling of Primate Behavior

## Description

**primater** is an R package for agent-based modeling (ABM) of primate behavior. It provides a flexible simulation framework for studying social interactions, movement ecology, resource competition, and mating dynamics in primate groups. The package allows researchers to configure world parameters, define agent attributes, and run stochastic simulations to explore emergent behavioral patterns.

Key features include:

- Configurable world dimensions and agent populations
- Group-living and solitary agent modes
- Energy balance tracking for individual agents
- Contest and mating interaction models
- Spatial movement with configurable sight, reach, and sinuosity parameters
- Built-in visualization and optional GIF output of simulation runs

## Installation

Install the development version from GitHub using `devtools`:

```r
# Install devtools if not already available
install.packages("devtools")

# Install primater
devtools::install_github("kevinrosenfield/primater")
```

After installation, load the package:

```r
library(primater)
```

## Usage

The basic simulation workflow consists of three steps: **setup**, **run**, and **analyze**.

### Quick Start

```r
library(primater)

# 1. Set up the simulation world and agents
setup(
  dimensions     = 2,
  liveInGroup    = FALSE,
  numberAgents   = 5,
  maleRangeProp  = 2,
  dayRangeProp   = 0.1,
  worldDiameter  = 70,
  refractory     = 0.1,
  fleeTime       = 0
)

# 2. Run the simulation
go(
  reps        = 1,
  GIF         = FALSE,
  plot        = TRUE,
  contestPlot = FALSE,
  matingPlot  = FALSE,
  reach       = 10,
  sight       = 75,
  sinuosity   = 0
)

# 3. Inspect the results
head(dfAgents)  # Agent-level data over time
head(dfABM)     # Global model parameters
```

### Advanced Example

A complete example script is included as `runPrimater.R` in the package. To run it:

```r
source("runPrimater.R")
```

### Clearing the Model

To reset the simulation state and remove stored data between runs:

```r
clearModel()
```

## Functions

| Function | Description |
|---|---|
| `setup()` | Main entry point. Configures the model environment, global parameters, and initializes agents. Wraps `setupABM()` and `setupAgents()`. |
| `setupABM()` | Configures the agent-based model environment: world dimensions, diameter, group settings, and global parameters. Stores results in `dfABM`. |
| `setupAgents()` | Creates individual agents with attributes such as sex, mass, attractiveness, and spatial position. Populates the agent list used by the simulation. |
| `go()` | Executes the simulation loop for a specified number of repetitions. Supports plotting, GIF generation, and configurable behavioral parameters (reach, sight, sinuosity). |
| `clearModel()` | Resets the simulation state, clearing all stored model data and agent histories. |
| `createModel()` | Core module (`createModel.R`). Constructs the initial model state and data structures required for simulation. |
| `energyBalance()` | Core module (`energyBalance.R`). Computes energy expenditure and intake for each agent per time step, updating agent energy levels. |
| `interact()` | Core module (`interact.R`). Handles agent–agent interactions including contests, mating events, and flee responses. |
| `move()` | Core module (`move.R`). Implements agent movement logic including directional movement, sinuosity, sight-based decisions, and range constraints. |

### Function Parameters

**`setup()` parameters:**

- `dimensions` – Number of spatial dimensions (default: 2).
- `liveInGroup` – Logical; whether agents live in a social group (default: FALSE).
- `numberAgents` – Number of agents to simulate.
- `maleRangeProp` – Proportional range multiplier for male agents.
- `dayRangeProp` – Proportion of the day spent ranging.
- `worldDiameter` – Diameter of the simulated world.
- `refractory` – Refractory period between mating events.
- `fleeTime` – Duration of flee response after a contest loss.

**`go()` parameters:**

- `reps` – Number of simulation repetitions.
- `GIF` – Logical; whether to generate an animated GIF of the simulation.
- `plot` – Logical; whether to display real-time plots.
- `contestPlot` – Logical; whether to show contest outcome plots.
- `matingPlot` – Logical; whether to show mating event plots.
- `reach` – Interaction reach distance.
- `sight` – Agent sight distance.
- `sinuosity` – Randomness in movement direction (0 = straight line).

## Data Structures

The simulation produces two primary data frames:

### `dfABM` – Global Model Parameters

Contains one row per simulation run with the following fields:

| Field | Description |
|---|---|
| `dimensions` | Number of spatial dimensions |
| `worldDiameter` | Diameter of the simulated world |
| `numberAgents` | Total number of agents |
| `liveInGroup` | Whether group living is enabled |
| `maleRangeProp` | Male range proportion multiplier |
| `dayRangeProp` | Day range proportion |
| `refractory` | Mating refractory period |
| `fleeTime` | Flee response duration |

### `dfAgents` – Agent State Over Time

Contains one row per agent per time step, recording:

| Field | Description |
|---|---|
| `agentID` | Unique agent identifier |
| `timeStep` | Simulation time step |
| `sex` | Agent sex (male/female) |
| `mass` | Agent body mass |
| `attractiveness` | Agent attractiveness score |
| `x`, `y` | Spatial coordinates |
| `energy` | Current energy level |
| `wins` | Number of contest wins |
| `losses` | Number of contest losses |
| `matingEvents` | Number of mating events |

## License

This package currently does not have a specified license. Please contact the maintainer for licensing information before using or distributing this software. If you are the package author, consider adding a license (e.g., MIT, GPL-3) to the `DESCRIPTION` file.

## Contribution Guidelines

Contributions are welcome and encouraged! To contribute:

1. **Fork** the repository on GitHub.
2. **Create a feature branch** for your changes (`git checkout -b my-feature`).
3. **Commit** your changes with clear, descriptive messages.
4. **Push** your branch to your fork (`git push origin my-feature`).
5. **Open a Pull Request** against the `master` branch of the original repository.

### Reporting Issues

- Open an issue on the [GitHub issue tracker](https://github.com/kevinrosenfield/primater/issues) for bug reports, feature requests, or questions.
- Please include a reproducible example when reporting bugs.

### Code Style

- Follow the [Google R Style Guide](https://google.github.io/styleguide/Rguide.html) or the [tidyverse style guide](https://style.tidyverse.org/).
- Include roxygen2 documentation for any new functions.

### Contact

- Maintainer: Kevin Rosenfield ([@kevinrosenfield](https://github.com/kevinrosenfield))
- Repository: https://github.com/kevinrosenfield/primater
