# primater – Agent-Based Modeling of Primate Behavior

## Description

**primater** is an R package that simulates animal behavior using agent-based modeling (ABM), with a particular focus on primate behavior. The package provides tools to set up agent-based models, run simulations, and analyze outcomes related to social interactions, movement, and resource competition.

The simulation models individual agents (primates) that move through a spatial environment, forage for food resources, interact with one another through competition and mating, and balance energy needs. Agents have individual attributes such as sex, mass, attractiveness, and home range. The model supports both 2D and 3D spatial environments and can simulate group-living or solitary social structures.

Key features:

- Configurable spatial world with resource patches and feeding sites
- Individual-based movement with sinuosity, home-range constraints, and fleeing behavior
- Male-male competition based on proximity and mass
- Female mate choice based on male attractiveness
- Energy balance modeling with foraging, feeding, and energy expenditure
- Optional real-time plotting and animated GIF output
- 2D and 3D simulation support

## Installation

You can install the development version of primater from GitHub:

```r
# Install devtools if not already installed
install.packages("devtools")

# Install primater
devtools::install_github("kevinrosenfield/primater")
```

## Usage

### Basic Example

```r
library(primater)

# Set up a 2D simulation with 5 agents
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

# Run the simulation for 1 repetition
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

# View the agent state data
head(dfAgents)

# Clear the model when done
clearModel()
```

### Advanced Example with Analysis

```r
library(primater)

# Set up a 3D simulation
setup(
  dimensions     = 3,
  liveInGroup    = TRUE,
  numberAgents   = 10,
  maleRangeProp  = 2,
  dayRangeProp   = 0.1,
  worldDiameter  = 100,
  refractory     = 1/365,
  fleeTime       = 0.25
)

# Run multiple repetitions
go(reps = 100, plot = TRUE, reach = 10, sight = 100, sinuosity = 30)

# Analyze results
summary(lm(Mates ~ Mass + Attractiveness, data = dfAgents))

# 3D visualization with plotly
library(plotly)
plot_ly(dfAgents, x = ~xCor, y = ~yCor, z = ~zCor,
        color = ~Sex, type = "scatter3d")

clearModel()
```

## Functions

### Setup Functions

| Function | Description |
|---|---|
| `setup(...)` | Main entry point. Initializes the ABM model by creating the global parameter list (`dfABM`), resource sites (`dfResources`), and agent data frame (`dfAgents`). Parameters include `dimensions` (2 or 3), `numberAgents`, `worldDiameter`, `liveInGroup`, `maleRangeProp`, `dayRangeProp`, `refractory`, `fleeTime`, `numberMales`, `numberPatches`, `sitesPerPatch`, `patchSpread`, `siteHourlyEnergy`, `siteMaxEnergy`, `energyNeedsPerKilo`, and `siteHourlyEnergyGrowth`. |
| `setupABM(...)` | Creates the `dfABM` list of global model parameters (world size, number of agents, territorial flags, range parameters, etc.). |
| `setupResources(...)` | Creates feeding site resource patches within the circular world. Parameters include `numberPatches`, `sitesPerPatch`, `patchSpread`, and `siteMaxEnergy`. |
| `setupAgents(df, numberMales, energyNeedsPerKilo)` | Creates the agent data frame with individual attributes (position, sex, mass, range, etc.). |

### Simulation Functions

| Function | Description |
|---|---|
| `go(reps, GIF, plot, contestPlot, matingPlot, reach, sight, sinuosity, siteMaxEnergy)` | Executes the simulation for a given number of repetitions (`reps`). Supports optional real-time plotting, animated GIF output, and contest/mating visualizations. |
| `clearModel()` | Resets the model by removing all global objects (`dfABM`, `dfAgents`, `dfResources`) and closing plot devices. |

### Movement Functions

| Function | Description |
|---|---|
| `move(df, sinuosity)` | Main movement function; updates agent heading, position, age, and flee time. Dispatches to `move2D()` or `move3D()` based on model dimensions. |
| `move2D(df)` | Updates 2D agent positions using heading and meters per hour. |
| `move3D(df)` | Updates 3D agent positions using heading and meters per hour. |
| `setHeading(df, numberAgents, sinuosity)` | Adjusts agent heading with sinuosity; redirects toward home if agent is near its range boundary. |
| `lookHome(df)` | Computes each agent's distance from current position to their origin (home). |
| `faceHome(xCor, xCorOrigin, yCor, yCorOrigin)` | Returns the heading angle toward home from a given position. |

### Interaction Functions

| Function | Description |
|---|---|
| `interact(df, numberAgents, reach)` | Main interaction dispatcher; computes distance matrix and calls `chooseMate()` and `compete()`. |
| `findNeighbors(df, numberAgents)` | Computes the pairwise Euclidean distance matrix between all agents. |
| `compete(dist.mat, df, reach)` | Handles male-male competition based on proximity and mass. Agents within `reach` distance may contest; the heavier agent wins. |
| `seekMate(dist.mat, df, sight)` | Implements male mate-seeking behavior within `sight` distance, respecting the refractory period. |
| `chooseMate(dist.mat, df, reach)` | Implements female mate choice based on male attractiveness for agents within `reach` distance. |

### Energy Balance Functions

| Function | Description |
|---|---|
| `checkHunger(df, resources, sight)` | Determines each agent's food-seeking probability and initiates feeding competition at shared sites. |
| `checkFoodSite(df, resources, sight, a)` | Finds the optimal feeding site for an agent based on distance, displacement probability, and available energy. |
| `faceFood(df, a)` | Orients an agent's heading toward their target food site. |
| `feed(df, resources, feedingSite)` | Processes feeding: updates agent energy, coordinates, and site energy depletion. |

## Data Structures

### `dfABM` (list)

Global model parameters stored as a named list:

| Field | Description |
|---|---|
| `numberAgents` | Total number of agents in the simulation |
| `Territorial` | Boolean; whether agents are territorial |
| `groupLiving` | Boolean; whether agents live in groups |
| `worldDiameterMeters` | Diameter of the circular world in meters |
| `dimensions` | Number of spatial dimensions (2 or 3) |
| `hour`, `day`, `year` | Current simulation time counters |
| `dailyActivityProp` | Proportion of day agents are active (`dayRangeProp`) |
| `refractory` | Minimum time between mating events for females |
| `fleeTime` | Duration an agent flees after losing a contest |
| `siteHourlyEnergy` | Hourly energy production per feeding site |
| `energyNeedsPerKilo` | Daily energy needs per kilogram of body mass |
| `siteHourlyEnergyGrowth` | Hourly energy regrowth rate at feeding sites |
| `siteMaxEnergy` | Maximum energy capacity per feeding site |
| `worldRadius` | Radius of the circular world |
| `worldSizeMetersDim` | World size adjusted for dimensions |
| `meanMaleRangeMetersDim`, `meanFemaleRangeMetersDim` | Mean home range radius by sex |
| `sdMaleRangeMetersDim`, `sdFemaleRangeMetersDim` | Standard deviation of home range by sex |

### `dfAgents` (data.frame)

Per-agent state data frame with one row per agent per time step:

| Field | Description |
|---|---|
| `agentID` | Unique agent identifier |
| `dimensions` | Number of spatial dimensions |
| `xCor`, `yCor`, `zCor` | Current spatial coordinates |
| `xCorOrigin`, `yCorOrigin`, `zCorOrigin` | Home (origin) coordinates |
| `distFromHome` | Distance from current position to home |
| `Age` | Current age of the agent |
| `Sex` | Agent sex (Male/Female) |
| `Mass` | Body mass (affects competition and energy needs) |
| `myDailyEnergyNeeds` | Daily energy requirement for this agent |
| `energyNeedsRemaining` | Remaining energy needed for the day |
| `siteMeanTravelDist` | Mean travel distance to feeding sites |
| `xCorFood`, `yCorFood`, `zCorFood` | Coordinates of target food site |
| `potentialFeedingSite` | Index of potential feeding site |
| `currentFeedingSite` | Index of current feeding site |
| `feeding` | Boolean; whether agent is currently feeding |
| `Attractiveness` | Mate attractiveness score (males) |
| `Wins`, `Losses` | Contest win/loss counts |
| `winRatio` | Ratio of wins to total contests |
| `Mates` | Number of successful matings |
| `potentialMate` | Index of potential mate |
| `sinceLastMate` | Time since last mating event |
| `chasing` | Boolean; whether agent is currently chasing |
| `fleeTimeLeft` | Remaining flee time after losing a contest |
| `Heading1`, `Heading2` | Current heading angles |
| `homeRangeMetersDim` | Home range size in meters |
| `homeRangeRadius` | Home range radius |
| `dayRangeMeters` | Daily travel range in meters |
| `metersPerHour` | Movement speed in meters per hour |

### `dfResources` (data.frame)

Feeding site resource data:

| Field | Description |
|---|---|
| `x`, `y` | Spatial coordinates of the feeding site |
| `energyRemaining` | Current energy available at this site |
| `agentFeeding` | ID of the agent currently feeding at this site (0 if none) |

## License

This package is currently released without a specified license. All rights are reserved by the author. If you wish to use or redistribute this software, please contact the maintainer.

## Contributing

Contributions are welcome! To contribute:

1. **Fork** the repository on GitHub.
2. **Create a feature branch** for your changes (`git checkout -b my-feature`).
3. **Commit** your changes with clear, descriptive messages.
4. **Push** your branch to your fork (`git push origin my-feature`).
5. **Open a pull request** against the `main` branch of the original repository.

Please report bugs or suggest features by opening an issue on the [GitHub issue tracker](https://github.com/kevinrosenfield/primater/issues).

### Code Style

- Follow the existing R code style in the repository.
- Add documentation comments (`#'`) for any new functions.
- Test your changes before submitting a pull request.

## Contact

**Maintainer:** Kevin Rosenfield ([@kevinrosenfield](https://github.com/kevinrosenfield))
