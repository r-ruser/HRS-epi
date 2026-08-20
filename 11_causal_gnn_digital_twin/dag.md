# DAG: Causal GNN / Digital Twin

## Simplified State Transition Model

```
S_t = {FI, ADL, IADL, Cognition, Depression, BMI, Diseases, Behaviors, SES}_t
                          |
                          v
                    S_{t+1} = Predicted State
```

## Full Causal Structure

```
Age_t ──────────────────────────────────────────┐
   │                                             │
   ├──→ Chronic Diseases_t ──→ ADL_t ──→ FI_t ──→ FI_{t+1}
   │         │                    │        ↑
   │         └──→ Depression_t ──┘        │
   │                    │                  │
   │                    └──→ Cognition_t ──┘
   │
   ├──→ BMI_t ──→ Physical Function_t ──→ FI_t
   │
   ├──→ SES_t ──→ Behaviors_t ──→ FI_t
   │         │         │
   │         │         ├──→ Physical Activity_t ──→ FI_t
   │         │         ├──→ Smoking_t ──→ FI_t
   │         │         └──→ Alcohol_t ──→ FI_t
   │         │
   │         └──→ Depression_t ──→ FI_t
   │
   └──→ Social_t ──→ Depression_t ──→ FI_t
```

## Intervention Node

```
do(Physical Activity_t = active) ──→ S_{t+1}
```

The counterfactual intervention modifies the physical activity node and propagates through the causal structure to predict S_{t+1}.

## Limitations of Current Model
1. Linear model assumes additive effects (no interactions)
2. No time-varying confounding adjustment
3. No latent variables modeled
4. Graph structure not learned from data (pre-specified)
