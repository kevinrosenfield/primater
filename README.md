# primater – Agent-Based Modeling of Primate Behavior

primater is an R package that simulates animal behavior using agent-based modeling, with a particular focus on primate behavior. The package provides tools to set up agent-based models, run simulations, and analyze outcomes related to social interactions, movement, and resource competition.

## Installation

You can install the development version from GitHub using the `devtools` package:

```r
devtools::install_github("kevinrosenfield/primater")
```

## Basic Usage

After installing, load the package:

```r
library(primater)
```

The main workflow involves:

1. Setting up the model with `setup()` (or `setupABM()` and `setupAgents()`).
2. Running the simulation with `go()`.
3. Analyzing results with the generated data frames `dfABM` and `dfAgents`.

A complete example can be found in the included script `runPrimater.R`. Here is a simplified snippet:

```r
# Set up a 2‑dimensional world with 5 agents
setup(dimensions = 2, liveInGroup = FALSE, numberAgents = 5,
      maleRangeProp = 2, dayRangeProp = 0.1, worldDiameter = 70,
      refractory = 0.1, fleeTime = 0)

# Run the simulation for one repetition (no GIF, with plotting)
go(reps = 1, GIF = FALSE, plot = TRUE, contestPlot = FALSE,
   matingPlot = FALSE, reach = 10, sight = 75, sinuosity = 0)

# Inspect the resulting agent data
head(dfAgents)
```

## Package Functions

- `setup()` / `setupABM()` – Configure the model environment and global parameters.
- `setupAgents()` – Create individual agents with attributes (sex, mass, attractiveness, etc.).
- `go()` – Execute the simulation for a given number of repetitions.
- `clearModel()` – Reset the model and remove stored data.
- `createModel.R`, `energyBalance.R`, `interact.R`, `move.R` – Core modules that handle agent movement, interactions, and energy balance.

## Data Structures

The simulation produces two main data frames:

- `dfABM`: contains global model parameters (world size, number of agents, etc.).
- `dfAgents`: records each agent's state over time (position, wins/losses, mating success, etc.).

## License

The license for this package is currently unspecified (see `DESCRIPTION`). Please contact the maintainer for licensing details.

## Contributing

Contributions are welcome! If you encounter bugs or have suggestions, please open an issue on the [GitHub repository](https://github.com/kevinrosenfield/primater). Pull requests with improvements to documentation, code, or examples are also encouraged.

## Contact

- Maintainer: Kevin Rosenfield (GitHub: @kevinrosenfield)
- Repository: https://github.com/kevinrosenfield/primater