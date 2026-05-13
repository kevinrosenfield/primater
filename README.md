# primater – Agent-Based Modeling of Primate Behavior

## Description

**primater** is an R package that simulates animal behavior using agent-based modeling, with a particular focus on primate behavior. The package provides tools to set up agent-based models, run simulations, and analyze outcomes related to social interactions, movement, and resource competition.

It is designed for researchers and students studying primate social dynamics, movement ecology, and behavioral ecology. The package allows users to configure model environments, create individual agents with diverse attributes, and execute simulations to explore emergent behavioral patterns.

## Installation

Install the development version from GitHub using `devtools`:

```r
# Install devtools if not already installed
install.packages("devtools")

# Install primater
devtools::install_github("kevinrosenfield/primater")
```

## Usage

The basic workflow involves setting up the model, running the simulation, and analyzing the results:

```r
# Load the package
library(primater)

# Set up the model environment and agents
setup()

# Run the simulation
go()

# Access results
dfABM    # Global model parameters
dfAgents # Agent states over time
```

A complete example is included in the `runPrimater.R` script shipped with the package.

### Alternative Setup

You can also configure the model in two separate steps:

```r
setupABM()    # Configure model environment and global parameters
setupAgents() # Create individual agents with attributes
go()          # Run the simulation
```

## Functions

| Function | Description |
|---|---|
| `setup()` | Convenience function that calls `setupABM()` and `setupAgents()` in sequence |
| `setupABM()` | Configure model environment and global parameters (world size, number of agents, etc.) |
| `setupAgents()` | Create individual agents with attributes (sex, mass, attractiveness, etc.) |
| `go()` | Execute the simulation for a given number of repetitions |
| `clearModel()` | Reset the model and remove all stored data |

### Core Modules

The package includes the following internal modules that drive the simulation logic:

- **createModel.R** – Initializes the model data structures and environment
- **energyBalance.R** – Computes energy expenditure and balance for each agent
- **interact.R** – Handles social interactions between agents (competition, mating, etc.)
- **move.R** – Implements movement rules and spatial dynamics for agents
- **setupAndGo.R** – Orchestrates the setup and simulation loop

## Data Structures

### `dfABM`

A data frame containing global model parameters:

| Field | Description |
|---|---|
| World size | Dimensions of the simulated environment |
| Number of agents | Total number of agents in the simulation |
| Other parameters | Additional configuration settings for the model run |

### `dfAgents`

A data frame tracking each agent's state over time:

| Field | Description |
|---|---|
| Position | Spatial coordinates of the agent |
| Wins/losses | Record of competitive interactions |
| Mating success | Reproductive outcomes |
| Sex | Agent sex |
| Mass | Body mass of the agent |
| Attractiveness | Attractiveness attribute |

## License

This package is currently unlicensed. See the `DESCRIPTION` file for more information. Contact the maintainer for licensing details.

If you use this software in your research, please cite the repository.

## Contribution Guidelines

Contributions are welcome! To contribute:

1. **Fork** the repository to your GitHub account.
2. **Create a new branch** for your feature or bugfix:
   ```bash
   git checkout -b feature/my-new-feature
   ```
3. **Commit** your changes with clear, descriptive messages.
4. **Push** your branch to your fork:
   ```bash
   git push origin feature/my-new-feature
   ```
5. **Open a Pull Request** against the `master` branch of the original repository.

### Reporting Issues

- Use the GitHub Issues tab to report bugs or request features.
- Please include a reproducible example when reporting bugs.

### Code Style

- Follow the existing R code style conventions used in the package.
- Ensure all functions are documented using roxygen2 comments.

### Testing

- Add tests for any new functionality.
- Run `R CMD check` before submitting a pull request to ensure the package builds correctly.
