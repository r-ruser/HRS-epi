# =============================================================================
# Method 12: Living DAG — v1 Expert-Informed DAG
# =============================================================================
library(dplyr)

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"

cat("=== Expert DAG Construction ===\n")

# Edge list with evidence grading
edges <- data.frame(
  edge_id = 1:25,
  exposure_node = c(
    "Education", "Education", "Income", "Income",
    "Physical_Activity", "Physical_Activity", "Smoking", "Alcohol",
    "Chronic_Diseases", "Chronic_Diseases", "Chronic_Diseases",
    "Depression", "Depression", "Depression",
    "Cognition", "Cognition",
    "BMI", "BMI",
    "Social_Isolation", "Social_Isolation",
    "Frailty", "Frailty", "Frailty",
    "Frailty", "Disability"
  ),
  outcome_node = c(
    "Income", "Health_Behaviors",
    "Chronic_Diseases", "Frailty",
    "Frailty", "Chronic_Diseases", "Frailty", "Frailty",
    "Frailty", "Disability", "Depression",
    "Frailty", "Cognition", "Disability",
    "Frailty", "Depression",
    "Frailty", "Chronic_Diseases",
    "Depression", "Frailty",
    "Disability", "Hospitalization", "Death",
    "Depression", "Death"
  ),
  temporal_order = c(
    "baseline→followup", "baseline→followup",
    "concurrent", "baseline→followup",
    "baseline→followup", "baseline→followup", "baseline→followup", "baseline→followup",
    "baseline→followup", "baseline→followup", "baseline→followup",
    "baseline→followup", "baseline→followup", "baseline→followup",
    "baseline→followup", "baseline→followup",
    "baseline→followup", "baseline→followup",
    "baseline→followup", "baseline→followup",
    "baseline→followup", "baseline→followup", "baseline→followup",
    "concurrent", "baseline→followup"
  ),
  evidence_type = c(
    "literature", "literature",
    "literature", "literature",
    "literature", "literature", "literature", "literature",
    "literature", "literature", "literature",
    "literature", "literature", "literature",
    "literature", "literature",
    "literature", "literature",
    "literature", "literature",
    "literature", "literature", "literature",
    "literature", "literature"
  ),
  effect_direction = c(
    "negative", "negative",
    "negative", "positive",
    "negative", "protective", "positive", "mixed",
    "positive", "positive", "positive",
    "positive", "negative", "positive",
    "positive", "positive",
    "U-shaped", "positive",
    "positive", "positive",
    "positive", "positive", "positive",
    "bidirectional", "positive"
  ),
  confidence = c(
    "established", "established",
    "established", "established",
    "established", "probable", "established", "uncertain",
    "established", "established", "probable",
    "established", "probable", "established",
    "established", "probable",
    "uncertain", "established",
    "probable", "established",
    "established", "established", "established",
    "candidate", "established"
  ),
  source = c(
    "Lancet 2013; Fried 2001", "CSDH 2008",
    "Marmot 2005", "Wilkinson 2001",
    "Fried 2001; Lancet 2013", "Pahor 2014", "Lancet 2013", "Oscarsson 2020",
    "Fried 2001", "Covinsky 2006", "Gould 2020",
    "Fried 2001", "Wilson 2003", "Covinsky 2006",
    "Sachs 2011", "Wilson 2003",
    "Hubert 2002", "Fried 2001",
    "Hawkley 2010", "Fried 2001",
    "Covinsky 2006", "Covinsky 2006", "Song 2019",
    "Gill 2006", "Covinsky 2006"
  ),
  stringsAsFactors = FALSE
)

cat("  Expert edges:", nrow(edges), "\n")
cat("  Established:", sum(edges$confidence == "established"), "\n")
cat("  Probable:", sum(edges$confidence == "probable"), "\n")
cat("  Uncertain:", sum(edges$confidence == "uncertain"), "\n")
cat("  Candidate:", sum(edges$confidence == "candidate"), "\n")

# Node list
nodes <- data.frame(
  node = c("Education", "Income", "Physical_Activity", "Smoking", "Alcohol",
           "Chronic_Diseases", "Depression", "Cognition", "BMI",
           "Social_Isolation", "Frailty", "Disability", "Hospitalization", "Death"),
  type = c("SES", "SES", "Behavior", "Behavior", "Behavior",
           "Disease", "Mental", "Mental", "Physical",
           "Social", "Outcome", "Outcome", "Outcome", "Outcome"),
  stringsAsFactors = FALSE
)

# Save
saveRDS(list(edges = edges, nodes = nodes),
        file.path(project_root, "12_living_dag", "05_results", "v1_expert_dag.rds"))

# Print edge table
cat("\n=== Edge Evidence Table (v1) ===\n")
for (i in 1:nrow(edges)) {
  cat(sprintf("  %s → %s [%s] (%s)\n",
              edges$exposure_node[i], edges$outcome_node[i],
              edges$confidence[i], edges$effect_direction[i]))
}
