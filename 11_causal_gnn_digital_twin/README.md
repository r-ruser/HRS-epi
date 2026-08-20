# Method 11: Causal GNN / Frailty Digital Twin

## Research Question
Can graph neural networks and sequence models predict individual frailty trajectories, and what do counterfactual simulations reveal about potential intervention effects?

## Estimand
- **Forecast:** E[S_{t+1} | S_t, A_t] (predictive)
- **Counterfactual:** E[S_{t+1} | do(A_t = a*)] (causal, under assumptions)

## Key Distinction
This method distinguishes **prediction** (forecast) from **causal counterfactual** prediction. The digital twin is a simulation tool, NOT a causal effect estimator per se.

## Data
- Source: HRS RAND + Harmonized
- Waves: 9-14 (2008-2018)
- State vector: FI, ADL, IADL, cognition, depression, BMI, diseases, behaviors

## Methods
1. Standard ML (linear, RF, GBM)
2. Neural networks (MLP, LSTM if feasible)
3. Counterfactual simulation under intervention scenarios

## Limitations
- Requires temporal validation (train on earlier waves, test on later)
- Split by person (HHIDPN) - no data leakage
- Cannot establish causality from prediction alone
