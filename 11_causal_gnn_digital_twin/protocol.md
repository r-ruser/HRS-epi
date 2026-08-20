# Protocol: Causal GNN / Frailty Digital Twin

## Objective
Build predictive models for individual frailty trajectories and explore counterfactual intervention scenarios using the "digital twin" framework.

## Design
1. **State vector construction:** Define S_t at each wave using clinical, functional, and behavioral variables
2. **Standard ML:** Linear regression, random forest, gradient boosting to predict S_{t+1}
3. **Neural networks:** MLP (or polynomial proxy if torch/keras unavailable)
4. **Counterfactual simulation:** For selected individuals, predict trajectories under intervention scenarios

## Key Assumptions
- Unconfoundedness for counterfactual interpretation
- Temporal ordering: S_t → S_{t+1}
- No interference between individuals

## Validation
- 80/20 train/test split by person (HHIDPN)
- Temporal validation: train waves 9-12, test waves 13-14
- Calibration assessment

## Ethical Considerations
- Digital twin predictions should NOT be used for individual clinical decisions
- Counterfactual predictions are simulations, not causal effects
- Results should be presented with appropriate uncertainty
