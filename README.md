# primater

## Description

**primater** is an R package for agent-based modeling (ABM) of primate behavior. It simulates the spatial behavior, social interactions, energy balance, and movement patterns of primate agents within a defined world. The package supports both 2D and 3D simulations and models key aspects of primate ecology including:

- **Movement**: Agents navigate within a world with configurable sinuosity and home range boundaries
- **Energy balance**: Agents seek and consume food resources to meet daily energy requirements
- **Social interaction**: Agents find neighbors, compete for resources, and seek mates
- **Resource dynamics**: Food patches grow and regenerate over time

The simulation is designed for researchers studying primate behavioral ecology, allowing exploration of how environmental parameters, group living, and individual traits influence primate behavior patterns.

## Installation

You can install the development version of primater from GitHub:

```r
# Install devtools if you haven't already
install.packages("devtools")

# Install primater
devtools::install_github("kevinrosenfield/primater")
```

Alternatively, clone the repository and install locally:

```bash
git clone https://github.com/kevinrosenfield/primater.git
```

```r
devtools::install_local("primater")
```

## Usage

### Quick Start

```r
# Load the package
library(primater)

# Set up the simulation with default parameters
setup()

# Run the simulation for 100 time steps
go(reps = 100)

# Set up with custom parameters
setup(
  dimensions = 3,
  numberAgents = 50,
  worldDiameter = 500,
  liveInGroup = TRUE,
  numberPatches = 5,
  sitesPerPatch = 8
)

# Run with visualization options
go(reps = 200, plot = TRUE, contestPlot = TRUE, matingPlot = TRUE)
```

### Simulation Workflow

1. **Initialize** the simulation with `setup()` — this creates the world, resources, and agents
2. **Run** the simulation with `go()` — this iterates through time steps, updating agent states
3. **Analyze** the results stored in the global objects `dfABM`, `dfAgents`, and `dfResources`

### Key Parameters

| Parameter | Default | Description |
|---|---|---|
| `dimensions` | 2 | Spatial dimensions (2 or 3) |
| `numberAgents` | random (2–100) | Number of primate agents |
| `worldDiameter` | random (25–1000) | Diameter of the world in meters |
| `liveInGroup` | TRUE | Whether agents live in groups |
| `maleRangeProp` | 0.25 | Male range as proportion of world |
| `dayRangeProp` | 0.1 | Daily range proportion |
| `refractory` | 1/365 | Mating refractory period |
| `fleeTime` | 0.25 | Time to flee after losing a contest |
| `siteHourlyEnergy` | 200 | Energy provided per hour at a food site |
| `energyNeedsPerKilo` | 25 | Energy needs per kilogram of body mass |
| `siteMaxEnergy` | 1000 | Maximum energy a food site can hold |
| `siteHourlyEnergyGrowth` | 2 | Hourly energy regrowth rate at food sites |

## Functions

### Model Setup

- **`setup(dimensions, numberAgents, worldDiameter, liveInGroup, maleRangeProp, dayRangeProp, refractory, fleeTime, numberMales, numberPatches, sitesPerPatch, patchSpread, siteHourlyEnergy, siteMaxEnergy, energyNeedsPerKilo, siteHourlyEnergyGrowth)`** — Initializes the complete ABM simulation by calling the sub-setup functions and creating global model objects.

- **`setupABM(dimensions, numberAgents, worldDiameter, liveInGroup, maleRangeProp, dayRangeProp, refractory, fleeTime, siteHourlyEnergy, energyNeedsPerKilo, siteHourlyEnergyGrowth, siteMaxEnergy)`** — Creates the core ABM parameter list (`dfABM`) with world dimensions, agent counts, and behavioral parameters.

- **`setupResources(numberPatches, sitesPerPatch, patchSpread, siteMaxEnergy)`** — Generates food resource patches distributed within the world radius. Each patch contains multiple feeding sites.

### Simulation Execution

- **`go(reps, GIF, plot, contestPlot, matingPlot, reach, sight, sinuosity, siteMaxEnergy)`** — Runs the main simulation loop for a specified number of iterations. Each iteration updates agent energy needs, finds neighbors, checks hunger, moves agents, seeks mates, and handles interactions. Supports optional visualization.

### Energy Balance

- **`checkHunger(df, resources, sight)`** — Evaluates each agent's hunger level and calculates the probability of food-seeking behavior based on remaining energy needs. Handles competition for food sites among agents.

- **`checkFoodSite(df, resources, sight, a)`** — Finds the nearest available food site within sight distance for an agent. Selection is weighted by displacement probability based on agent mass.

### Social Interaction

- **`findNeighbors(df, numberAgents)`** — Computes a pairwise distance matrix between all agents in 2D or 3D space.

- **`interact(df, numberAgents, reach)`** — Main interaction dispatcher that coordinates mate selection and competition between agents within reach.

- **`compete(dist.mat, df, reach)`** — Handles contest interactions between nearby male agents. The winner is determined by a mass-weighted probability. The loser receives a `fleeTimeLeft` penalty.

### Movement

- **`move(df, sinuosity)`** — Main movement function that updates agent headings, positions, ages, and flee times.

- **`move2D(df)` / `move3D(df)`** — Updates agent positions in 2D or 3D space based on current heading and speed (`metersPerHour`).

- **`setHeading(df, numberAgents, sinuosity)`** — Dispatches to 2D or 3D heading adjustment based on simulation dimensions.

- **`setHeading2D(df, numberAgents, sinuosity)` / `setHeading3D(df, numberAgents, sinuosity)`** — Adjusts agent heading with configurable sinuosity. Redirects agents toward their home range center when approaching world boundaries.

## Data Structures

### dfABM (Model Parameters)

A list containing the global simulation parameters:

| Field | Type | Description |
|---|---|---|
| `numberAgents` | numeric | Total number of agents |
| `Territorial` | logical | Whether agents are territorial |
| `groupLiving` | logical | Whether agents live in groups |
| `worldDiameterMeters` | numeric | World diameter in meters |
| `dimensions` | integer | Spatial dimensions (2 or 3) |
| `hour` / `day` / `year` | numeric | Current simulation time |
| `dailyActivityProp` | numeric | Proportion of day agents are active |
| `dayRangeProp` | numeric | Daily range as proportion of world |
| `refractory` | numeric | Mating refractory period |
| `fleeTime` | numeric | Time to flee after losing contest |
| `siteHourlyEnergy` | numeric | Energy per hour from feeding site |
| `energyNeedsPerKilo` | numeric | Energy needs per kg body mass |
| `siteHourlyEnergyGrowth` | numeric | Resource regrowth rate |
| `siteMaxEnergy` | numeric | Maximum energy at a food site |
| `worldRadius` | numeric | Computed world radius |
| `meanMaleRangeMetersDim` / `sdMaleRangeMetersDim` | numeric | Male range statistics |
| `meanFemaleRangeMetersDim` / `sdFemaleRangeMetersDim` | numeric | Female range statistics |

### dfAgents (Agent Data)

A data frame with one row per agent:

| Field | Type | Description |
|---|---|---|
| `agentID` | integer | Unique agent identifier |
| `xCor` / `yCor` / `zCor` | numeric | Current spatial coordinates |
| `xCorOrigin` / `yCorOrigin` | numeric | Original/home coordinates |
| `Mass` | numeric | Agent body mass |
| `Sex` | character | Agent sex (M/F) |
| `Heading1` / `Heading2` | numeric | Current heading angles |
| `metersPerHour` | numeric | Movement speed |
| `homeRangeRadius` | numeric | Home range radius |
| `distFromHome` | numeric | Distance from home range center |
| `feeding` | logical | Whether agent is currently feeding |
| `potentialFeedingSite` | integer | Candidate food site index |
| `currentFeedingSite` | integer | Current food site index |
| `xCorFood` / `yCorFood` | numeric | Food site coordinates |
| `energyNeedsRemaining` | numeric | Remaining energy requirement |
| `siteMeanTravelDist` | numeric | Mean travel distance to food sites |
| `fleeTimeLeft` | numeric | Remaining flee time |
| `Wins` / `Losses` | integer | Contest win/loss counts |
| `chasing` | logical | Whether agent is chasing |
| `potentialMate` | integer | Candidate mate index |
| `sinceLastMate` | numeric | Time since last mating |
| `Age` | numeric | Agent age |

### dfResources (Resource Data)

A data frame representing food sites:

| Field | Type | Description |
|---|---|---|
| `x` | numeric | X coordinate of food site |
| `y` | numeric | Y coordinate of food site |
| `energyRemaining` | numeric | Current energy available at site |
| `agentFeeding` | integer | ID of agent currently feeding (NA if unoccupied) |

## License

This package is currently unlicensed. Please contact the repository owner for licensing information before using or distributing this software.

## Contributing

Contributions are welcome! To contribute:

1. **Fork** the repository to your GitHub account
2. **Create a feature branch** from `master`:
   ```bash
   git checkout -b feature/your-feature-name
   ```
3. **Make your changes** and commit with descriptive messages
4. **Test** your changes to ensure existing functionality is not broken
5. **Push** your branch to your fork:
   ```bash
   git push origin feature/your-feature-name
   ```
6. **Open a Pull Request** against the `master` branch of the original repository

### Guidelines

- Follow the existing R code style and conventions
- Add documentation for any new functions using roxygen2 comments
- Include examples in function documentation where applicable
- Keep commits focused and descriptive
- Be respectful and constructive in code reviews
