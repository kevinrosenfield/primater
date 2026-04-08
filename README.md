# primater

## Description
primater is an R package for agent‑based modelling of primate behavior. It provides a framework to simulate social interactions, movement, and resource competition within a virtual environment. The package includes functions to set up the simulation world, define agents, run the model, and analyze results.

## Installation
Install the development version from GitHub:

```r
# install devtools if not already installed
install.packages("devtools")
devtools::install_github("kevinrosenfield/primater")
```

## Usage
Load the package and run a simple simulation:

```r
library(primater)

# 1. Set up the model
setup(dimensions = 2,
      liveInGroup = FALSE,
      numberAgents = 5,
      maleRangeProp = 2,
      dayRangeProp = 0.1,
      worldDiameter = 70,
      refractory = 0.1,
      fleeTime = 0)

# 2. Execute the simulation
go(reps = 1, GIF = FALSE, plot = TRUE, contestPlot = FALSE,
   matingPlot = FALSE, reach = 10, sight = 75, sinuosity = 0)

# 3. Inspect results
head(dfAgents)
```

For a complete example, see `runPrimater.R` in the repository.

## Functions
The package exposes the following high‑level functions:

- `setup()` / `setupABM()` – Initialise the simulation environment and global parameters.
- `setupAgents()` – Create agents with attributes such as sex, mass, and attractiveness.
- `go()` – Run the model for a specified number of repetitions.
- `clearModel()` – Reset the model and clear stored data.
- Core modules (`createModel.R`, `energyBalance.R`, `interact.R`, `move.R`) implement movement, interactions, and energy dynamics.

## Data Structures
Two main data frames are generated:

- `dfABM` – Global model settings (world size, number of agents, etc.).
- `dfAgents` – Time‑series records for each agent (position, wins/losses, mating success, etc.).

## License
The repository does not currently specify a license. Please refer to the `DESCRIPTION` file or contact the maintainer for clarification.

## Contributing
Contributions are welcome! Please follow these steps:

1. Fork the repository.
2. Create a new branch for your feature or fix.
3. Make your changes, ensuring that code follows the existing style.
4. Add or update documentation and tests as appropriate.
5. Submit a pull request with a clear description of your changes.

For detailed guidelines, see the `CONTRIBUTING.md` (if present) or open an issue to discuss major changes.
