# Estimand: Causal GNN / Digital Twin

## Primary Estimand: Individual Counterfactual Trajectory

### Forecast Estimand
**E[S_{t+1} | S_t, A_t]**
- What is the expected future health state given current state and observed treatment?
- This is a PREDICTION, not a causal effect

### Counterfactual Estimand
**E[Y^{a*}] = E[Y | do(A = a*)]**
- What would an individual's frailty trajectory look like under a hypothetical intervention?
- Requires causal assumptions (unconfoundedness, positivity)

## Important Distinction

| Aspect | Forecast | Counterfactual |
|--------|----------|----------------|
| Question | "What will happen?" | "What would happen if...?" |
| Assumption | None (pure prediction) | Unconfoundedness |
| Method | ML/regression | g-computation, TMLE |
| Validity | Internal (test set) | Causal (under assumptions) |

## This Method's Contribution
The digital twin framework allows visualization of individual-level trajectories under different scenarios. However, it does NOT replace proper causal inference methods (Methods 02-04, 06-07).

## Caveats
1. Individual predictions have high uncertainty
2. Counterfactual predictions assume the model captures all causal pathways
3. Extrapolation beyond observed data is unreliable
4. Treatment rules derived from digital twins need validation in RCTs
