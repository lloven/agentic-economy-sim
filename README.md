# Simulation Code for: Real-Time AI Service Economy

Simulation study for the paper:

> **Real-Time AI Service Economy: A Framework for Agentic Computing Across the Continuum**
> Submitted to IEEE Transactions on Services Computing.

## Research context

The paper argues that the **structure of the service-dependency DAG is a first-order determinant of feasibility and welfare** in real-time AI service markets. Specifically:

- Tree/linear DAGs produce polymatroidal feasibility regions, enabling stable markets and tractable mechanism design.
- Entangled DAGs introduce complementarities that cause unstable prices and NP-hard welfare maximisation.

The proposed remedy is a **hybrid management architecture**: cross-domain integrators encapsulate complex subgraphs into resource slices with polymatroidal interfaces, restoring tractability at the market layer.

## What this project simulates

A heterogeneous device-edge-cloud environment with three compute tiers. Autonomous agents generate latency-sensitive tasks (value decays exponentially with latency; hard deadline = drop). Market clearing uses tatonnement (iterative price adjustment) over per-tier capacities, with an online logistic model that learns deadline-feasibility success rates from round outcomes.

### Experiments

| Experiment | What varies | Key metrics |
|---|---|---|
| **Exp 1** | DAG topology x load | Latency, drop rate, utilisation, price volatility |
| **Exp 2** | N agents x topology | Latency, deadline satisfaction, welfare |
| **Exp 3** | Policy x topology x load | Latency, drop rate, coverage, price volatility |
| **Exp 4** | Architecture x topology x load x N | Latency, drop rate, welfare, price volatility |

## Requirements

- **R** (>= 4.1)
- R packages: `targets`, `tarchetypes`, `tidyverse`, `RColorBrewer`, `patchwork`, `scales`, `future`

Install all dependencies:

```r
install.packages(c("targets", "tarchetypes", "tidyverse", "RColorBrewer", "patchwork", "scales", "future"))
```

## Running the pipeline

```r
targets::tar_make()              # run the full pipeline
targets::tar_visnetwork()        # visualise the target DAG
targets::tar_outdated()          # check what needs rebuilding
targets::tar_read(exp1_summary_table)  # load a result
```

## File structure

```
_targets.R            # pipeline definition
R/
  sim_helpers.R       # shared: DAG, env, agents, tasks, execution, trust, metrics
  sim_market.R        # market engine: tatonnement + online success learning
  sim_exp1.R          # Exp 1: DAG topology x load
  sim_exp2.R          # Exp 2: agent scaling x topology
  sim_exp3.R          # Exp 3: governance policy effects
  sim_exp4.R          # Exp 4: naive vs hybrid architecture
  plots_exp1.R        # Exp 1 figures
  plots_exp2.R        # Exp 2 figures
  plots_exp3.R        # Exp 3 figures
  plots_exp4.R        # Exp 4 figures
  plot_helpers.R      # shared plot utilities (theme, palettes)
```

## Key model parameters

All parameters are set in `_targets.R`.

| Parameter | Default | Role |
|---|---|---|
| `n_agents` | 50 | Default agent count |
| `n_rounds` | 200 | Rounds per simulation run |
| `n_seeds` | 10 | Monte Carlo seeds per condition |
| `task_deadlines` | {100, 150, 200} | Task deadlines (ms) |
| `lambda_l` | 0.005 | Per-ms latency decay; delta(T) = exp(-0.005 * T) |
| `integ_efficiency_sp` | 0.75 | Integrator efficiency for SP topology |
| `integ_efficiency_ent` | 0.85 | Integrator efficiency for entangled topology |
| `integ_eta` | 0.15 | Integrator slice price step size |

## Citation

If you use this code, please cite:

```bibtex
@article{loven2025rtaise,
  title   = {Real-Time {AI} Service Economy: A Framework for Agentic Computing Across the Continuum},
  author  = {Lov\'{e}n, Lauri and others},
  journal = {IEEE Transactions on Services Computing},
  year    = {2025},
  note    = {Submitted}
}
```
