# primater

## Description

**primater** is an R package for agent-based modeling of primate behavior. It provides a framework for simulating the interactions, movement, and energy balance of primate agents in a spatial environment. The package enables researchers to model complex social behaviors and ecological dynamics of primate groups, including feeding, resting, moving, and social interactions between individual agents.

## Installation

You can install the development version of primater from GitHub using `devtools`:

```r
# Install devtools if you haven't already
install.packages("devtools")

# Install primater
devtools::install_github("kevinrosenfield/primater")
```

## Usage

### Basic Workflow

```r
library(primater)

# Initialize the model with default parameters
setup()

# Run one simulation step
go()

# Run multiple steps
for (i in 1:100) {
  go()
}

# Access the simulation data
head(dfABM)      # Global model parameters and state
head(dfAgents)   # Agent-level data over time

# Clear the current model to start fresh
clearModel()
```

### Custom Parameters

```r
# Set up the model with custom parameters before running
setupABM(num_agents = 20, grid_size = 50)

# Run the simulation
for (i in 1:500) {
  go()
}
```

## Functions

### Core Functions

| Function | Description |
|---|---|
| `setup()` | Initialize the agent-based model with default parameters and create the environment |
| `setupABM()` | Configure global ABM parameters (number of agents, grid dimensions, etc.) |
| `setupAgents()` | Initialize individual primate agents with starting attributes (energy, position, etc.) |
| `go()` | Advance the simulation by one time step, executing all sub-modules (movement, interaction, energy) |
| `clearModel()` | Reset all model state, clearing `dfABM` and `dfAgents` data frames |

### Internal Modules

These functions are called internally by `go()` each time step and generally do not need to be called directly:

| Module | File | Description |
|---|---|---|
| `createModel.R` | Model creation | Sets up the spatial environment and initializes the world grid |
| `energyBalance.R` | Energy dynamics | Updates each agent's energy based on feeding, resting, and movement costs |
| `interact.R` | Social interactions | Handles agent-agent interactions including grooming, aggression, and proximity |
| `move.R` | Agent movement | Computes and updates agent positions based on behavioral rules and environmental cues |

## Data Structures

### `dfABM` — Global Model Parameters

A data frame storing the global state and parameters of the simulation. Key columns include:

| Column | Type | Description |
|---|---|---|
| `tick` | integer | Current simulation time step |
| `num_agents` | integer | Number of agents in the simulation |
| `grid_size` | integer | Dimensions of the spatial grid |
| `food_availability` | numeric | Current food availability in the environment |

### `dfAgents` — Agent-Level Data

A data frame recording the state of each agent at every time step. Key columns include:

| Column | Type | Description |
|---|---|---|
| `tick` | integer | Simulation time step |
| `agent_id` | integer | Unique agent identifier |
| `x` | numeric | X-coordinate of agent position |
| `y` | numeric | Y-coordinate of agent position |
| `energy` | numeric | Current energy level of the agent |
| `behavior` | character | Current behavior (e.g., "feed", "rest", "move", "groom") |
| `interact_partner` | integer | ID of interaction partner (NA if no interaction) |

## License

This project is licensed under the terms specified in the `DESCRIPTION` file. Please refer to the repository for the most current licensing information.

## Contribution Guidelines

Contributions are welcome! To contribute:

1. **Fork** the repository to your own GitHub account
2. **Create a branch** for your feature or bug fix:
   ```bash
   git checkout -b feature/my-new-feature
   ```
3. **Commit** your changes with clear, descriptive messages:
   ```bash
   git commit -m "Add new feature: description of changes"
   ```
4. **Push** your branch to your fork:
   ```bash
   git push origin feature/my-new-feature
   ```
5. **Open a Pull Request** against the `main` branch of the original repository

### Reporting Issues

- Use the [GitHub Issues](https://github.com/kevinrosenfield/primater/issues) page to report bugs or request features
- Please include a clear description, expected behavior, and a minimal reproducible example when applicable

### Code Style

- Follow the [Google R Style Guide](https://google.github.io/styleguide/Rguide.html) for R code
- Use meaningful variable and function names
- Add roxygen2 documentation for all exported functions
