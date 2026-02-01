# ==================================================
# 0. Packages
# ==================================================
library(tidyverse)
library(arules)
library(arulesViz)
library(readr)
library(here)
library(reshape2)
library(GGally)
library(viridis)
library(gridExtra)
library(openxlsx)

# ==================================================
# 1. Load clustering and PCA data
# ==================================================
source(here("scripts", "clustering_and_dim_redu.R"))

# ==================================================
# 2. Prepare data for association rules
# ==================================================
assoc_data <- cluster_pca %>%
  mutate(
    geo = cluster_kmeans$geo,
    country = cluster_kmeans$country,
    cluster_name = cluster_kmeans$cluster_name
  )

pc_names <- colnames(cluster_pca)

# Discretize PCs: Low / Medium / High
for(pc in pc_names){
  assoc_data[[paste0(pc, "_cat")]] <- cut(
    assoc_data[[pc]],
    breaks = quantile(assoc_data[[pc]], probs = c(0, 1/3, 2/3, 1), na.rm = TRUE),
    labels = c("Low", "Medium", "High"),
    include.lowest = TRUE
  )
}

# ==================================================
# 3. PC -> Cluster rules (aggregate across years) - Small dataset safe
# ==================================================

assoc_cat <- assoc_data %>%
  select(ends_with("_cat"), cluster_name) %>%
  mutate(across(everything(), as.factor))

trans <- as(assoc_cat, "transactions")
rhs_items <- paste0("cluster_name=", unique(cluster_kmeans$cluster_name))

# Lower support/confidence for small dataset
rules <- apriori(
  trans,
  parameter = list(supp = 0.1, conf = 0.55, minlen = 2, maxlen = 5),
  appearance = list(rhs = rhs_items, default = "lhs"),
  control = list(verbose = TRUE)
)

# Safe handling: proceed only if any rules found
if(length(rules) > 0){
  
  # Skip redundancy removal (small dataset)
  rules <- sort(rules, by="lift", decreasing=TRUE)
  
  # Add extra metrics
  quality(rules)$leverage <- interestMeasure(rules, measure="leverage", transactions=trans)
  quality(rules)$conviction <- interestMeasure(rules, measure="conviction", transactions=trans)
  
  # -------------------------------
  # Save rules as CSV and Excel
  # -------------------------------
  rule_df <- as(rules, "data.frame")
  rule_df$rule_name <- paste0("Rule_", seq_along(rules), ": ", labels(rules))
  write.csv(rule_df, here("outputs", "association_rules_named.csv"), row.names = FALSE)
  # Optional Excel output
  if(requireNamespace("writexl", quietly=TRUE)){
    writexl::write_xlsx(rule_df, here("outputs", "association_rules_named.xlsx"))
  }
  
  # -------------------------------
  # Table plot of rules as PNG
  # -------------------------------
  top_rules <- head(rules, 10)  # top 10
  top_df <- as(top_rules, "data.frame")
  top_df$rule_label <- paste0("Rule_", seq_along(top_rules))
  
  png(here("images", "rules_top_table.png"), width=1400, height=900)
  gridExtra::grid.table(top_df %>% select(rule_label, rules, support, confidence, lift))
  dev.off()
  
  # -------------------------------
  # Top rules barplot: Support
  # -------------------------------
  png(here("images", "rules_top10_support.png"), width=1200, height=900)
  ggplot(top_df, aes(x=reorder(rule_label, support), y=support, fill=lift)) +
    geom_col() +
    coord_flip() +
    scale_fill_viridis_c(option="C") +
    theme_minimal() +
    labs(title="Top 10 Rules by Support", x="Rule", y="Support", fill="Lift")
  dev.off()
  
  # -------------------------------
  # Scatter plot: confidence vs lift
  # -------------------------------
  png(here("images", "rules_scatter.png"), width=1200, height=900)
  ggplot(top_df, aes(x=lift, y=confidence, size=leverage, color=conviction)) +
    geom_point(alpha=0.8) +
    scale_color_viridis_c() +
    theme_minimal() +
    labs(title="Top 10 Rule Metrics", x="Lift", y="Confidence", color="Conviction", size="Leverage")
  dev.off()
  
  # -------------------------------
  # Simple network-like graph of rules
  # -------------------------------
  # Only works if arulesViz is installed
  if(length(top_rules) > 0){
    png(here("images", "rules_graph.png"), width=1200, height=900)
    plot(top_rules, method="graph", control=list(type="items"))
    dev.off()
  }
  
  # -------------------------------
  # Coverage per rule
  # -------------------------------
  coverage_df <- data.frame(
    rule_name = rule_df$rule_name,
    cluster = sapply(labels(rules), function(x) gsub(".*=>\\{(.*)\\}","\\1",x)),
    coverage = interestMeasure(rules, measure="coverage", transactions=trans)
  )
  write.csv(coverage_df, here("outputs", "rules_coverage.csv"), row.names=FALSE)
  
} else {
  message("No PC->Cluster rules found with current thresholds. Consider lowering support/confidence further.")
}


# ==================================================
# 4. Yearly PC -> Cluster rules (2015-2020) - safe for small datasets
# ==================================================
years <- 2015:2020
rule_trends <- list()

for(y in years){
  year_data <- build_year_data(
    cluster_data_all,
    year = y,
    scaling_params = scaling_params,
    pca_rotation = pca_res$rotation[, 1:5],
    cluster_centroids = cluster_means[, pc_names],
    cluster_names = cluster_names_labels
  )$pca %>% as.data.frame()
  
  if(nrow(year_data) == nrow(cluster_kmeans)) year_data$cluster_name <- cluster_kmeans$cluster_name
  
  # Discretize PCs
  for(pc in pc_names){
    year_data[[paste0(pc, "_cat")]] <- cut(
      year_data[[pc]],
      breaks = quantile(year_data[[pc]], probs = c(0,1/3,2/3,1), na.rm=TRUE),
      labels=c("Low","Medium","High"),
      include.lowest=TRUE
    )
  }
  
  assoc_year <- year_data %>% select(ends_with("_cat"), cluster_name) %>% mutate(across(everything(), as.factor))
  trans_year <- as(assoc_year, "transactions")
  
  # Lower thresholds for small dataset
  rules_year <- apriori(
    trans_year,
    parameter = list(supp = 0.1, conf = 0.55, minlen = 2, maxlen = 5),
    appearance = list(rhs = rhs_items, default = "lhs")
  )
  
  if(length(rules_year) > 0){
    # Skip redundancy removal
    rules_year <- sort(rules_year, by="lift", decreasing=TRUE)
    
    # Save rules table per year
    rule_df_year <- as(rules_year, "data.frame")
    rule_df_year$rule_name <- paste0("Year_", y, "_Rule_", seq_along(rules_year), ": ", labels(rules_year))
    write.csv(rule_df_year, here("outputs", paste0("association_rules_year_", y, ".csv")), row.names=FALSE)
    
    # Save PNG table for year
    if(requireNamespace("gridExtra", quietly=TRUE)){
      png(here("images", paste0("rules_table_year_", y, ".png")), width=1400, height=900)
      gridExtra::grid.table(rule_df_year %>% select(rule_name, rules, support, confidence, lift))
      dev.off()
    }
    
    # Add for trend plotting
    rule_trends[[as.character(y)]] <- data.frame(
      rule = labels(rules_year),
      support = quality(rules_year)$support,
      confidence = quality(rules_year)$confidence
    )
    
  } else {
    message("No rules found for year ", y)
  }
}

# -------------------------------
# Temporal trend plot (support)
# -------------------------------
if(length(rule_trends) > 0){
  trend_df <- bind_rows(rule_trends, .id="year")
  trend_df$year <- as.numeric(trend_df$year)
  
  png(here("images", "rules_temporal_trends.png"), width=1200, height=900)
  ggplot(trend_df, aes(x=year, y=support, color=rule)) +
    geom_line(size=1) + geom_point() +
    theme_minimal() +
    labs(title="Support of Rules Over Time", x="Year", y="Support")
  dev.off()
} else {
  message("No rules found for any year. Temporal trend plot skipped.")
}

# ==================================================
# 5. Rule trends over time
# ==================================================
if(length(rule_trends) > 0){
  trend_df <- bind_rows(rule_trends)
  
  png(here("images", "rules_temporal_trends.png"), width=1200, height=900)
  ggplot(trend_df, aes(x=year, y=support, color=rule)) +
    geom_line(size=1) + geom_point() +
    theme_minimal() +
    labs(title="Support of Rules Over Time", x="Year", y="Support")
  dev.off()
}

# ==================================================
# 6. PC -> PC rules (optional, usually empty)
# ==================================================
pc_trans <- assoc_data %>%
  select(ends_with("_cat")) %>%
  mutate(across(everything(), as.factor)) %>%
  as("transactions")

pc_rules <- apriori(
  pc_trans,
  parameter=list(supp=0.12, conf=0.65, minlen=2, maxlen=3),
  appearance=list(rhs=NULL, default="lhs")
)

if(length(pc_rules) > 0){
  message("Unexpectedly found PC->PC rules")
} else {
  message("No PC->PC rules found (expected for small dataset)")
}

# ==================================================
# 7. Frequent itemsets and correlations
# ==================================================
# Frequent itemsets
freq_items <- eclat(trans, parameter=list(supp=0.1, maxlen=3))
freq_df <- as(freq_items, "data.frame")
write.csv(freq_df, here("outputs", "frequent_itemsets.csv"), row.names=FALSE)

# Correlation matrix of discretized PCs
pc_corr <- assoc_data %>%
  select(ends_with("_cat")) %>%
  mutate(across(everything(), ~as.integer(.))) %>%
  cor(use="pairwise.complete.obs")
write.csv(pc_corr, here("outputs", "pc_correlation_matrix.csv"), row.names=TRUE)

# ==================================================
# 8. Experimental rules: Region / Country / Cluster (robust version)
# ==================================================

# Define experimental rule sets
rule_sets <- list(
  "Region_to_PC"       = list(lhs="geo", rhs=grep("_cat$", names(assoc_data), value=TRUE)),
  "Region_to_Cluster"  = list(lhs="geo", rhs="cluster_name"),
  "Country_to_PC"      = list(lhs="country", rhs=grep("_cat$", names(assoc_data), value=TRUE)),
  "Country_to_Cluster" = list(lhs="country", rhs="cluster_name"),
  "Cluster_to_Country" = list(lhs="cluster_name", rhs="country")
)

# Loop over each experimental rule set
for(rs_name in names(rule_sets)){
  
  lhs_col <- rule_sets[[rs_name]]$lhs
  rhs_col <- rule_sets[[rs_name]]$rhs
  
  message("Processing rule set: ", rs_name)
  
  # -------------------------------
  # Prepare transactions
  # -------------------------------
  assoc_subset <- assoc_data %>%
    select(all_of(c(lhs_col, rhs_col))) %>%
    mutate(across(everything(), as.factor))
  
  trans_subset <- as(assoc_subset, "transactions")
  
  # Prepare RHS items for apriori
  if(length(rhs_col) == 1){
    rhs_items_subset <- paste0(rhs_col, "=", unique(assoc_subset[[rhs_col]]))
  } else {
    rhs_items_subset <- unlist(lapply(rhs_col, function(col) {
      paste0(col, "=", unique(assoc_subset[[col]]))
    }))
  }
  
  # -------------------------------
  # Run Apriori with small dataset thresholds
  # -------------------------------
  rules_exp <- apriori(
    trans_subset,
    parameter = list(supp=0.1, conf=0.55, minlen=2, maxlen=4),
    appearance = list(rhs=rhs_items_subset, default="lhs"),
    control = list(verbose=TRUE)
  )
  
  # -------------------------------
  # Check if rules were found
  # -------------------------------
  if(length(rules_exp) == 0){
    message("No rules found for ", rs_name, " with current thresholds.")
    next
  }
  
  # -------------------------------
  # Sort by lift and add extra metrics
  # -------------------------------
  rules_exp <- sort(rules_exp, by="lift", decreasing=TRUE)
  quality(rules_exp)$leverage <- interestMeasure(rules_exp, measure="leverage", transactions=trans_subset)
  quality(rules_exp)$conviction <- interestMeasure(rules_exp, measure="conviction", transactions=trans_subset)
  
  # -------------------------------
  # Convert to data.frame and parse lhs/rhs
  # -------------------------------
  rule_df_exp <- as(rules_exp, "data.frame") %>%
    mutate(
      rule_name = paste0(rs_name, "_Rule_", seq_along(rules_exp), ": ", labels(rules_exp)),
      lhs = gsub("\\{(.*)\\} => \\{.*\\}", "\\1", rules),
      rhs = gsub(".* => \\{(.*)\\}", "\\1", rules)
    )
  
  # -------------------------------
  # Save CSV & Excel
  # -------------------------------
  write.csv(rule_df_exp, here("outputs", paste0("rules_", rs_name, ".csv")), row.names=FALSE)
  if(requireNamespace("writexl", quietly=TRUE)){
    writexl::write_xlsx(rule_df_exp, here("outputs", paste0("rules_", rs_name, ".xlsx")))
  }
  
  # -------------------------------
  # Save table as PNG
  # -------------------------------
  png(here("images", paste0("rules_table_", rs_name, ".png")), width=1400, height=900)
  gridExtra::grid.table(
    rule_df_exp %>% select(rule_name, lhs, rhs, support, confidence, lift, leverage, conviction)
  )
  dev.off()
  
  # -------------------------------
  # Save network-like graph (top 10 rules)
  # -------------------------------
  if(length(rules_exp) > 0){
    png(here("images", paste0("rules_graph_", rs_name, ".png")), width=1200, height=900)
    plot(head(rules_exp,10), method="graph", control=list(type="items"))
    dev.off()
  }
  
  message("Saved ", length(rules_exp), " rules for ", rs_name)
}
