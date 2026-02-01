# ==================================================
# Packages
# ==================================================
library(tidyverse)
library(readr)
library(factoextra)
library(cluster)
library(clustertend)
library(corrplot)
library(GGally)      # scatterplot matrices
library(RColorBrewer)
library(patchwork)   # for combining plots
library(VIM)         # KNN imputation replacement
library(fmsb)        # radar charts
library(scales)
library(sf)
library(giscoR)
library(ggplot2)
library(dplyr)
library(cluster)      # for clustering functions
library(clustertend)  # for Hopkins statistic
library(corrplot)     # correlation plot
library(reshape2)
library(RColorBrewer)
library(ggrepel)
library(viridis)
library(gifski) 
library(transformr)
library(gganimate)
library(forcats)
library(openxlsx)

set.seed(1)

# ==================================================
# Helper function: minimal cleaning
# ==================================================
clean_numeric <- function(x) {
  x %>%
    na_if(":") %>%
    str_replace(",", ".") %>%                  # decimal comma → dot
    str_replace_all("[^0-9\\.\\-]", "") %>%    # remove flags (e, b, u, p, spaces)
    na_if("") %>%
    as.numeric()
}

# ==================================================
# Helper function: robust imputation by group
# ==================================================
impute_median <- function(x, group) {
  x_imputed <- ifelse(
    is.na(x),
    ave(x, group, FUN = function(z) {
      m <- median(z, na.rm = TRUE)
      if (is.na(m)) median(x, na.rm = TRUE) else m
    }),
    x
  )
  return(x_imputed)
}

# ==================================================
# 1. Import Eurostat datasets and store original_datasets
# ==================================================
# These will be used by build_year_data() for multi-year workflow
gdp <- read_tsv("data/gdp.tsv", show_col_types = FALSE)
income <- read_tsv("data/disposable_income.tsv", show_col_types = FALSE)                                         
employment <- read_tsv("data/employment_rate.tsv", show_col_types = FALSE)                                       
unemployment <- read_tsv("data/unemployment_rate.tsv", show_col_types = FALSE)                                   
poverty <- read_tsv("data/poverty_rate.tsv", show_col_types = FALSE) 
internet <- read_tsv("data/households_with_internet.tsv", show_col_types = FALSE) 
life_expectancy <- read_tsv("data/life_expectancy.tsv", show_col_types = FALSE) 
education <- read_tsv("data/tertiary_education_attainment.tsv", show_col_types = FALSE) 
material_deprivation <- read_tsv("data/material_deprivation.tsv", show_col_types = FALSE)
risk_poverty_social_exclusion <- read_tsv("data/risk_poverty_social_exclusion.tsv", show_col_types = FALSE)

# Multi-year original datasets for build_year_data()
original_datasets <- list(
  gdp = gdp,
  income = income,
  employment = employment,
  unemployment = unemployment,
  poverty = poverty,
  material_deprivation = material_deprivation,
  risk_poverty_social_exclusion = risk_poverty_social_exclusion,
  internet = internet,
  life_expectancy = life_expectancy,
  education = education
)

# Check dimensions
lapply(original_datasets, dim)

# Check first rows to ensure correct import
lapply(original_datasets, head)

# Check for duplicate rows
lapply(original_datasets, function(df) sum(duplicated(df)))

# ==================================================
# 2. Function to pick best year (max coverage)
# ==================================================
best_year <- function(...) {
  datasets <- list(...)
  
  years <- Reduce(intersect, lapply(datasets, function(df) {
    names(df)[grepl("^\\d{4}$", names(df))]
  }))
  
  coverage <- sapply(years, function(y) {
    Reduce(`&`, lapply(datasets, function(df) !is.na(df[[y]]))) %>% sum()
  })
  
  as.integer(names(coverage)[which.max(coverage)])
}

# Select the best year automatically
year_selected <- best_year(
  gdp,
  income,
  employment,
  unemployment,
  poverty,
  material_deprivation,
  risk_poverty_social_exclusion,
  internet,
  life_expectancy,
  education
)
print(paste("Selected year for analysis:", year_selected))

# ==================================================
# 3. Clean and pivot datasets (multi-year compatible)
# ==================================================
clean_pivot <- function(df, value_name, meta_cols) {
  df %>%
    rename(meta = 1) %>%
    separate(meta, into = meta_cols, sep = ",", extra = "merge", fill = "right") %>%
    pivot_longer(cols = matches("^\\d{4}$"), names_to = "time", values_to = value_name) %>%
    mutate(
      time = as.integer(time),
      !!sym(value_name) := clean_numeric(.data[[value_name]])
    ) %>%
    filter(!grepl("ZZ", geo))  # keep all regions
}

gdp_clean <- clean_pivot(gdp, "gdp_pps", c("freq", "unit", "geo"))
income_clean <- clean_pivot(income, "disposable_income", c("freq", "unit", "direct", "na_item", "geo"))
employment_clean <- clean_pivot(employment, "employment_rate", c("freq", "unit", "sex", "age", "geo"))
unemployment_clean <- clean_pivot(unemployment, "unemployment_rate", c("freq", "isced11", "sex", "age", "unit", "geo"))
poverty_clean <- clean_pivot(poverty, "poverty_rate", c("freq", "unit", "geo"))
internet_clean <- clean_pivot(internet, "internet_access", c("freq", "unit", "geo"))
life_expectancy_clean <- clean_pivot(life_expectancy, "life_expectancy", c("freq", "unit", "age", "sex", "geo"))
education_clean <- clean_pivot(education, "tertiary_edu", c("freq", "unit", "isced11", "age", "sex", "geo"))
material_deprivation_clean <- clean_pivot(
  material_deprivation,
  "material_deprivation_rate",
  c("freq", "unit", "geo")
)

risk_poverty_social_exclusion_clean <- clean_pivot(
  risk_poverty_social_exclusion,
  "risk_poverty_social_exclusion_rate",
  c("freq", "unit", "geo")
)

# ==================================================
# 4. Aggregate by geo (year-wise)
# ==================================================
aggregate_year_geo <- function(df, value_col) {
  df %>%
    group_by(geo, time) %>%
    summarise(!!sym(value_col) := mean(.data[[value_col]], na.rm = TRUE), .groups = "drop")
}

gdp_clean   <- aggregate_year_geo(gdp_clean, "gdp_pps")
income_clean <- aggregate_year_geo(income_clean, "disposable_income")
employment_clean <- aggregate_year_geo(employment_clean, "employment_rate")
unemployment_clean <- aggregate_year_geo(unemployment_clean, "unemployment_rate")
poverty_clean <- aggregate_year_geo(poverty_clean, "poverty_rate")
internet_clean <- aggregate_year_geo(internet_clean, "internet_access")
life_expectancy_clean <- aggregate_year_geo(life_expectancy_clean, "life_expectancy")
education_clean <- aggregate_year_geo(education_clean, "tertiary_edu")
material_deprivation_clean <- aggregate_year_geo(
  material_deprivation_clean,
  "material_deprivation_rate"
)

risk_poverty_social_exclusion_clean <- aggregate_year_geo(
  risk_poverty_social_exclusion_clean,
  "risk_poverty_social_exclusion_rate"
)


# ==================================================
# 4. Merge datasets (all years)
# ==================================================
cluster_data_all <- gdp_clean %>%
  full_join(income_clean, by = c("geo", "time")) %>%
  full_join(employment_clean, by = c("geo", "time")) %>%
  full_join(unemployment_clean, by = c("geo", "time")) %>%
  full_join(poverty_clean, by = c("geo", "time")) %>%
  full_join(material_deprivation_clean, by = c("geo", "time")) %>%
  full_join(risk_poverty_social_exclusion_clean, by = c("geo", "time")) %>%
  full_join(internet_clean, by = c("geo", "time")) %>%
  full_join(life_expectancy_clean, by = c("geo", "time")) %>%
  full_join(education_clean, by = c("geo", "time")) %>%
  mutate(country = substr(geo, 1, 2)) %>%
  distinct()

# ==================================================
# 5. Missing Values (multi-year compatible)
# ==================================================

na_summary_vars <- cluster_data_all %>%
  filter(time == year_selected) %>%  # show NA summary for reference year
  summarise(across(
    -c(geo, country, time),
    ~ sum(is.na(.)),
    .names = "NA_{.col}"
  ))

print("Missing values per variable (reference year):")
print(na_summary_vars)

na_summary_regions <- cluster_data_all %>%
  filter(time == year_selected) %>%
  mutate(na_count = rowSums(is.na(across(-c(geo, country, time))))) %>%
  arrange(desc(na_count))

print("Top regions by missing indicators (reference year):")
print(head(na_summary_regions, 15))

regions_with_na <- cluster_data_all %>%
  filter(time == year_selected & if_any(-c(geo, country, time), is.na)) %>%
  distinct(geo, country)

cat("Number of regions with at least one NA (reference year):", nrow(regions_with_na), "\n")

regions_missing_social <- cluster_data_all %>%
  filter(time == year_selected &
           is.na(poverty_rate) &
           is.na(internet_access) &
           is.na(life_expectancy) &
           is.na(tertiary_edu)) %>%
  select(geo, country)

cat("Regions missing all social indicators (reference year):", nrow(regions_missing_social), "\n")
print(regions_missing_social)

# Missing Values Visualization

# Ensure the images folder exists
if(!dir.exists("images")) dir.create("images")

# Bar plot: NA counts per variable
na_per_var <- cluster_data_all %>%
  filter(time == year_selected) %>%
  summarise(across(
    -c(geo, country, time),
    ~ sum(is.na(.)),
    .names = "NA_{.col}"
  )) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "na_count") %>%
  mutate(variable = str_remove(variable, "^NA_")) %>%
  arrange(desc(na_count))

p_na_vars <- ggplot(na_per_var, aes(x = reorder(variable, -na_count), y = na_count, fill = variable)) +
  geom_col() +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal() +
  labs(
    title = paste("Missing Values per Variable —", year_selected),
    x = "Variable",
    y = "Number of Missing Values",
    fill = "Variable"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Save plot
ggsave("images/na_per_variable.png", p_na_vars, width = 8, height = 5, dpi = 300)

# Heatmap: NA presence per region
na_region_matrix <- cluster_data_all %>%
  filter(time == year_selected) %>%
  select(-time) %>%  # remove time column
  mutate(across(-c(geo, country), ~ ifelse(is.na(.), 1, 0)))  # 1 = NA, 0 = not NA

# Identify which columns are pivotable
pivot_cols <- setdiff(names(na_region_matrix), c("geo", "country"))

if(length(pivot_cols) == 0){
  stop("No columns to pivot. Check your dataset after filtering for year_selected.")
}

na_region_long <- na_region_matrix %>%
  pivot_longer(
    cols = all_of(pivot_cols),
    names_to = "variable",
    values_to = "is_na"
  )

# Now plot
p_na_heatmap <- ggplot(na_region_long, aes(x = variable, y = geo, fill = factor(is_na))) +
  geom_tile(color = "white") +
  scale_fill_manual(values = c("0" = "grey90", "1" = "red"), labels = c("Present", "Missing")) +
  theme_minimal() +
  labs(
    title = paste("Missing Values Heatmap by Region —", year_selected),
    x = "Variable",
    y = "Region (geo)",
    fill = ""
  ) +
  theme(axis.text.y = element_text(size = 6))

# Save plot
ggsave("images/na_heatmap_regions.png", p_na_heatmap, width = 8, height = 12, dpi = 300)

# ==================================================
# 6. KNN Imputation with median fallback (reference year)
# ==================================================
vars_for_imputation <- c(
  "gdp_pps", "disposable_income",
  "employment_rate", "unemployment_rate",
  "poverty_rate",
  "material_deprivation_rate",
  "risk_poverty_social_exclusion_rate",
  "internet_access", "life_expectancy", "tertiary_edu"
)


cluster_ref_year <- cluster_data_all %>% filter(time == year_selected)

cluster_knn_imputed <- kNN(cluster_ref_year[vars_for_imputation], k = 5, imp_var = FALSE)

cluster_complete <- cluster_ref_year %>%
  mutate(across(
    all_of(vars_for_imputation),
    ~ ifelse(
      is.na(cluster_knn_imputed[[cur_column()]]),
      impute_median(cluster_knn_imputed[[cur_column()]], country),
      cluster_knn_imputed[[cur_column()]]
    )
  ))

# ==================================================
# 7. Log-transform GDP and Income & Labour market efficiency
# ==================================================
cluster_complete <- cluster_complete %>%
  mutate(
    log_gdp = log1p(gdp_pps),
    log_income = log1p(disposable_income)
  )

cluster_complete <- cluster_complete %>%
  mutate(labour_efficiency = employment_rate / (employment_rate + unemployment_rate))

# ==================================================
# 8. Scale variables (reference year) - save scaling params
# ==================================================

scale_vars <- c(
  "log_gdp", "log_income", "labour_efficiency",
  "poverty_rate",
  "material_deprivation_rate",
  "risk_poverty_social_exclusion_rate",
  "internet_access",
  "life_expectancy",
  "tertiary_edu"
)

cluster_scaled <- cluster_complete %>%
  select(all_of(scale_vars)) %>%
  scale(center = TRUE, scale = TRUE)

# Save scaling parameters for temporal analysis
scaling_params <- list(
  center = attr(cluster_scaled, "scaled:center"),
  scale  = attr(cluster_scaled, "scaled:scale")
)

# ==================================================
# 9. Principal Component Analysis (PCA) - reference year
# ==================================================

pca_res <- prcomp(cluster_scaled, center = FALSE, scale. = FALSE)

# --------------------------------------------------
# 9.1 Explained variance (scree plot)
# --------------------------------------------------
eig_vals <- get_eigenvalue(pca_res)
print(eig_vals)

p_scree <- fviz_eig(pca_res, addlabels = TRUE, ylim = c(0, 60)) +
  labs(title = "PCA Scree Plot - % Variance Explained (Reference Year)")

# Save scree plot
ggsave("images/pca_scree_plot.png", p_scree, width = 8, height = 5, dpi = 300)
p_scree

# --------------------------------------------------
# 9.2 PCA Loadings Table
# --------------------------------------------------
loadings <- round(pca_res$rotation[, 1:5], 2)
print(loadings)

# Save loadings table as CSV
write.csv(loadings, "outputs/pca_loadings.csv", row.names = TRUE)

# --------------------------------------------------
# 9.3 Top contributing variables per PC
# --------------------------------------------------
top_contributors <- function(loadings_df, top_n = 3){
  contrib_list <- list()
  for(i in 1:ncol(loadings_df)){
    pc_load <- loadings_df[, i]
    top_vars <- sort(abs(pc_load), decreasing = TRUE)[1:top_n]
    cat("\nPrincipal Component", i, "top", top_n, "contributors:\n")
    print(pc_load[names(top_vars)])
    contrib_list[[colnames(loadings_df)[i]]] <- pc_load[names(top_vars)]
  }
  return(contrib_list)
}

top_contrib <- top_contributors(loadings, top_n = 3)

# --------------------------------------------------
# 9.4 Variable Contribution Plot (All PCs)
# --------------------------------------------------
p_var_contrib <- fviz_pca_var(
  pca_res,
  col.var = "contrib",
  gradient.cols = c("#4575b4", "#ffffbf", "#d73027"),
  repel = TRUE
) +
  labs(title = "Variable Contributions to PCA Dimensions (Reference Year)")

ggsave("images/pca_variable_contributions.png", p_var_contrib, width = 8, height = 6, dpi = 300)
p_var_contrib

# --------------------------------------------------
# 9.5 Individual PC Contribution Bars
# --------------------------------------------------
library(reshape2)
loadings_melt <- melt(loadings[, 1:5])
colnames(loadings_melt) <- c("Variable", "PC", "Loading")

p_pc_bar <- ggplot(loadings_melt, aes(x = reorder(Variable, Loading), y = Loading, fill = Loading > 0)) +
  geom_bar(stat = "identity") +
  facet_wrap(~ PC, scales = "free_y") +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#1b9e77", "FALSE" = "#d95f02"), guide = FALSE) +
  theme_minimal() +
  labs(title = "Variable Loadings per Principal Component (Reference Year)",
       x = "Variable", y = "Loading")

ggsave("images/pca_individual_loadings.png", p_pc_bar, width = 10, height = 6, dpi = 300)
p_pc_bar

# --------------------------------------------------
# 9.7 Retain first 5 PCs and assign readable names
# --------------------------------------------------
pca_names <- c(
  "Socioeconomic_development_and_inclusion",
  "Labour_productivity_vs_health_and_human_capital",
  "Income_and_output_with_social_inequality",
  "Income_driven_vs_education_based_wellbeing",
  "GDP_intensity_vs_household_and_human_capital"
)

cluster_pca <- as.data.frame(pca_res$x[, 1:5])
colnames(cluster_pca) <- pca_names

# PC1 — Socioeconomic development and inclusion
# This component captures a broad gradient of socioeconomic development, contrasting
# regions with high digital connectivity, labour efficiency and educational attainment
# against regions characterized by higher poverty, material deprivation and risk of social exclusion.
# It reflects an integrated model of development where economic performance, human capital and 
# social inclusion tend to co-evolve.

# PC2 — Labour productivity vs health and human capital

# This component represents a structural trade-off between labour productivity and human development outcomes,
# with higher labour efficiency associated with lower life expectancy and educational attainment.
# It differentiates production-intensive regions from those prioritizing human capital and health outcomes.

# PC3 — Income and output with social inequality

# This component highlights regions where high levels of GDP and household income coexist
# with elevated levels of material deprivation and social exclusion. 
# It reflects patterns of uneven development, suggesting that aggregate economic prosperity
# does not necessarily translate into broadly shared social outcomes.

# PC4 — Income-driven vs education-based wellbeing

# This component distinguishes regions where wellbeing is primarily associated with 
# income levels from those where lower poverty and deprivation are more closely linked 
# to higher educational attainment. It captures differences in the structural foundations 
# of social outcomes across regions.

# PC5 — GDP intensity vs household and human capital

# This component contrasts regions with high GDP intensity against those with 
# higher household income and educational attainment. It reflects situations where 
# economic output is weakly connected to household-level wellbeing and human capital development.

# ==================================================
# 10. Correlation check + Hopkins
# ==================================================

# --------------------------------------------------
# 10.1 Select variables for correlation and clustering
# --------------------------------------------------
vars_for_corr <- cluster_complete %>%
  select(
    log_gdp,
    log_income,
    labour_efficiency,
    unemployment_rate,
    poverty_rate,
    material_deprivation_rate,
    risk_poverty_social_exclusion_rate,
    internet_access,
    life_expectancy,
    tertiary_edu
  )

# --------------------------------------------------
# 10.2 Compute correlation matrix
# --------------------------------------------------
cor_matrix <- cor(vars_for_corr, use = "pairwise.complete.obs")
print(round(cor_matrix, 2))

# Save correlation plot
png("images/correlation_matrix.png", width = 800, height = 600)
corrplot(cor_matrix, method = "ellipse", type = "upper", tl.cex = 0.8,
         title = "Correlation Matrix - Reference Year", mar = c(0,0,1,0))
dev.off()

# --------------------------------------------------
# 10.3 Hopkins statistic for clustering tendency
# --------------------------------------------------
# Convert to numeric matrix for hopkins()
vars_matrix <- as.matrix(vars_for_corr)

set.seed(1)
hopkins_stat <- hopkins(vars_matrix, n = nrow(vars_matrix)-1)  # n = sample size

cat("Hopkins statistic (clustering tendency):", round(hopkins_stat$H, 3), "\n")

if(hopkins_stat$H < 0.5){
  cat("Data has clusterable structure (H < 0.5)\n")
} else {
  cat("Data may not have strong clusterable structure (H >= 0.5)\n")
}

# ==================================================
# 11. Optimal clusters (Elbow & Silhouette) in PCA space
# ==================================================

# ----------------------------
# 11.1 Elbow method
# ----------------------------
elbow_plot <- fviz_nbclust(cluster_pca, kmeans, method = "wss") +
  labs(title = "Elbow Method (PCA space - Reference Year)")

# Save as PNG
png("images/elbow_method_pca.png", width = 800, height = 600)
print(elbow_plot)
dev.off()

# ----------------------------
# 11.2 Silhouette method
# ----------------------------
silhouette_plot <- fviz_nbclust(cluster_pca, kmeans, method = "silhouette") +
  labs(title = "Silhouette Method (PCA space - Reference Year)")

# Save as PNG
png("images/silhouette_method_pca.png", width = 800, height = 600)
print(silhouette_plot)
dev.off()

# ----------------------------
# 11.3 Set optimal k
# ----------------------------
# So according to the analysis the most optimal is 2 but 3 is not far behind.
# So three clusters will be.
k_opt <- 3
cat("Chosen number of clusters (k_opt):", k_opt, "\n")


# ==================================================
# 12. build_year_data() function (multi-year compatible, fully polished)
# ==================================================
build_year_data <- function(merged_data,
                            year,
                            scaling_params = NULL,
                            pca_rotation = NULL,
                            cluster_centroids = NULL,
                            cluster_names = NULL) {
  
  # ----------------------------
  # 1. Filter the selected year
  # ----------------------------
  df_year <- merged_data %>%
    filter(time == year) %>%
    mutate(country = substr(geo, 1, 2))
  
  # ----------------------------
  # 2. Variables to impute
  # ----------------------------
  vars_for_impute <- setdiff(names(df_year), c("geo", "country", "time"))
  
  # Ensure numeric for KNN
  for(v in vars_for_impute){
    df_year[[v]] <- as.numeric(df_year[[v]])
  }
  
  # ----------------------------
  # 3. Impute missing values (KNN + median by country)
  # ----------------------------
  if(any(is.na(df_year[vars_for_impute]))){
    df_knn <- kNN(df_year[vars_for_impute], k = 5, imp_var = FALSE)
    
    df_year[vars_for_impute] <- lapply(vars_for_impute, function(v){
      x <- df_knn[[v]]
      na_idx <- is.na(x)
      if(any(na_idx)){
        x[na_idx] <- impute_median(x[na_idx], df_year$country[na_idx])
      }
      return(x)
    }) %>% as.data.frame()
    
    # Preserve geo, country, time
    df_year[c("geo", "country", "time")] <- df_year[c("geo", "country", "time")]
  }
  
  # ----------------------------
  # 4. Derived variables
  # ----------------------------
  if("gdp_pps" %in% names(df_year)) df_year$log_gdp <- log1p(df_year$gdp_pps)
  if("disposable_income" %in% names(df_year)) df_year$log_income <- log1p(df_year$disposable_income)
  
  if(all(c("employment_rate", "unemployment_rate") %in% names(df_year))){
    df_year$labour_efficiency <- df_year$employment_rate /
      (df_year$employment_rate + df_year$unemployment_rate)
  }
  
  # ----------------------------
  # 5. Scaling (optional)
  # ----------------------------
  scale_vars <- c("log_gdp", "log_income", "labour_efficiency",
                  "poverty_rate", "internet_access", "life_expectancy", "tertiary_edu")
  existing_vars <- intersect(scale_vars, names(df_year))
  
  df_scaled <- df_year
  if(!is.null(scaling_params) & length(existing_vars) > 0){
    df_scaled[existing_vars] <- sweep(df_scaled[existing_vars], 2, scaling_params$center[existing_vars], FUN = "-")
    df_scaled[existing_vars] <- sweep(df_scaled[existing_vars], 2, scaling_params$scale[existing_vars], FUN = "/")
  }
  
  # ----------------------------
  # 6. PCA projection (optional)
  # ----------------------------
  df_pca <- NULL
  if(!is.null(pca_rotation) & length(existing_vars) >= ncol(pca_rotation)){
    df_pca <- as.data.frame(as.matrix(df_scaled[, existing_vars]) %*% pca_rotation[existing_vars, , drop = FALSE])
    
    pc_names <- c(
      "Socioeconomic_development_and_inclusion",
      "Labour_productivity_vs_health_and_human_capital",
      "Income_and_output_with_social_inequality",
      "Income_driven_vs_education_based_wellbeing",
      "GDP_intensity_vs_household_and_human_capital"
    )[1:ncol(df_pca)]
    
    colnames(df_pca) <- pc_names
    
    # Assign clusters if centroids & names provided
    if(!is.null(cluster_centroids) & !is.null(cluster_names)){
      assign_cluster <- function(row, centroids){
        dists <- apply(centroids, 1, function(cent) sqrt(sum((row - cent)^2)))
        return(cluster_names[which.min(dists)])
      }
      df_pca$cluster_name <- apply(df_pca, 1, assign_cluster, centroids = cluster_centroids)
    }
  }
  
  # ----------------------------
  # 7. Return
  # ----------------------------
  return(list(
    data = df_year,
    scaled = df_scaled,
    pca = df_pca
  ))
}

# ==================================================
# 13. K-means, Hierarchical, PAM clustering (single-year)
# ==================================================

# ----------------------------
# 13.0 Cluster labels & colors
# ----------------------------
cluster_names_labels <- c(
  "Highly_developed_and_socially_inclusive_regions",
  "Income-led_growth_regions",
  "Unevenly_developed_and_socially_excluded_regions"
)

cluster_colors <- c(
  "Highly_developed_and_socially_inclusive_regions" = "#1b9e77",
  "Income-led_growth_regions" = "#d95f02",
  "Unevenly_developed_and_socially_excluded_regions" = "#7570b3"
)

# ----------------------------
# 13.1 K-means clustering
# ----------------------------
km_res <- kmeans(cluster_pca[, 1:5], centers = k_opt, nstart = 25)
cluster_kmeans <- cluster_complete %>% mutate(cluster = factor(km_res$cluster))

p_kmeans <- fviz_cluster(
  km_res, data = cluster_pca[, 1:5],
  geom = "point",
  ellipse.type = "convex",
  palette = cluster_colors,
  ggtheme = theme_minimal()
) + labs(title = "K-means Clusters (PCA Scores)")

ggsave("images/kmeans_clusters_pca.png", p_kmeans, width = 8, height = 6, dpi = 300)

# ----------------------------
# 13.2 Hierarchical clustering
# ----------------------------
dist_mat <- dist(cluster_pca[, 1:5])
hc_res <- hclust(dist_mat, method = "ward.D2")
hc_clusters <- cutree(hc_res, k = k_opt)
cluster_hc <- cluster_complete %>% mutate(cluster = factor(hc_clusters))

p_hc <- fviz_dend(
  hc_res, k = k_opt,
  cex = 0.6,
  k_colors = cluster_colors,
  color_labels_by_k = TRUE,
  rect = TRUE
) + labs(title = "Hierarchical Clustering Dendrogram")

ggsave("images/hierarchical_dendrogram.png", p_hc, width = 10, height = 6, dpi = 300)

# ----------------------------
# 13.3 PAM clustering
# ----------------------------
pam_res <- pam(cluster_pca[, 1:5], k = k_opt)
cluster_pam <- cluster_complete %>% mutate(cluster = factor(pam_res$clustering))

# ----------------------------
# 13.4 Silhouette plots
# ----------------------------
sil_kmeans <- silhouette(km_res$cluster, dist_mat)
sil_hc <- silhouette(hc_clusters, dist_mat)
sil_pam <- silhouette(pam_res$clustering, dist_mat)

sil_list <- list(K_means = sil_kmeans, Hierarchical = sil_hc, PAM = sil_pam)

for(name in names(sil_list)){
  p_sil <- fviz_silhouette(sil_list[[name]]) + 
    labs(title = paste(name, "Silhouette Plot"))
  
  ggsave(paste0("images/silhouette_", tolower(name), ".png"), p_sil, width = 8, height = 6, dpi = 300)
}

# ----------------------------
# 14. Cluster profiles & naming
# ----------------------------
pc_names <- c(
  "Socioeconomic_development_and_inclusion",
  "Labour_productivity_vs_health_and_human_capital",
  "Income_and_output_with_social_inequality",
  "Income_driven_vs_education_based_wellbeing",
  "GDP_intensity_vs_household_and_human_capital"
)[1:ncol(cluster_pca)]

cluster_means <- bind_cols(cluster_kmeans, cluster_pca) %>%
  group_by(cluster) %>%
  summarise(
    across(all_of(pc_names), mean),
    .groups = "drop"
  ) %>%
  arrange(desc(Socioeconomic_development_and_inclusion + Income_and_output_with_social_inequality)) %>%
  mutate(cluster_name = factor(cluster_names_labels, levels = cluster_names_labels))

# Attach cluster names to all clustering results
for(df in c("cluster_kmeans", "cluster_hc", "cluster_pam")){
  assign(
    df,
    get(df) %>%
      left_join(cluster_means %>% select(cluster, cluster_name), by = "cluster") %>%
      mutate(cluster_name = factor(cluster_name, levels = cluster_names_labels))
  )
}

# ----------------------------
# 14.1 Radar & Bar chart preparation
# ----------------------------
radar_data <- cluster_means %>%
  select(all_of(pc_names)) %>%
  as.data.frame()
row.names(radar_data) <- cluster_means$cluster_name

radar_data <- rbind(
  apply(radar_data, 2, max),
  apply(radar_data, 2, min),
  radar_data
)

png("images/cluster_profiles_radar.png", width = 800, height = 600)
par(mar = c(1,1,1,1))
radarchart(
  radar_data,
  axistype = 1,
  pcol = cluster_colors[row.names(radar_data)[-c(1,2)]],
  pfcol = scales::alpha(cluster_colors[row.names(radar_data)[-c(1,2)]], 0.3),
  plwd = 2,
  cglcol = "grey", cglty = 1, axislabcol = "grey",
  vlcex = 0.8,
  title = "Cluster Profiles (Mean PCA Scores)"
)
legend(
  "topright",
  legend = row.names(radar_data)[-c(1,2)],
  col = cluster_colors[row.names(radar_data)[-c(1,2)]],
  lwd = 2
)
dev.off()

# Melt for ggplot
cluster_means_melt <- cluster_means %>%
  select(
    cluster_name,
    Socioeconomic_development_and_inclusion:
      GDP_intensity_vs_household_and_human_capital
  ) %>%
  melt(
    id.vars = "cluster_name",
    variable.name = "PC",
    value.name = "MeanScore"
  )

# Bar plot
p_cluster_bar <- ggplot(cluster_means_melt, aes(x = PC, y = MeanScore, fill = cluster_name)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = cluster_colors, name = "Cluster") +
  theme_minimal() +
  labs(
    title = "Mean PCA Scores by Cluster",
    x = "Principal Component",
    y = "Mean Score"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("images/cluster_profiles_bar.png", p_cluster_bar, width = 8, height = 5, dpi = 300)

p_cluster_heat <- ggplot(cluster_means_melt, aes(x = PC, y = cluster_name, fill = MeanScore)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "red", mid = "white", high = "blue", midpoint = 0) +
  theme_minimal() +
  labs(
    title = "Cluster Profiles Heatmap (Mean PCA Scores)",
    x = "Principal Component",
    y = "Cluster"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("images/cluster_profiles_heatmap.png", p_cluster_heat, width = 8, height = 5, dpi = 300)

# ==================================================
# 15. Mapping clusters (countries & NUTS-2 regions)
# ==================================================

# ----------------------------
# 15.1 Region clusters (NUTS-2)
# ----------------------------
region_clusters <- cluster_kmeans %>%
  select(geo, country, cluster_name)

# ----------------------------
# 15.2 Country-level clusters (majority vote)
# ----------------------------
country_clusters <- region_clusters %>%
  group_by(country) %>%
  summarise(
    cluster_name = {
      tbl <- table(cluster_name)
      max_count <- max(tbl)
      top_clusters <- names(tbl)[tbl == max_count]  
      sort(top_clusters)[1]                        
    },
    .groups = "drop"
  )

# ----------------------------
# 15.3 List of countries per cluster
# ----------------------------
countries_per_cluster <- country_clusters %>%
  group_by(cluster_name) %>%
  summarise(countries = paste(country, collapse = ", "), .groups = "drop")

write.csv(countries_per_cluster, "outputs/countries_per_cluster.csv", row.names = FALSE)

# ----------------------------
# 15.4 List of regions per cluster
# ----------------------------
regions_per_cluster <- region_clusters %>%
  group_by(cluster_name) %>%
  summarise(regions = paste(geo, collapse = ", "), .groups = "drop")

write.csv(regions_per_cluster, "outputs/regions_per_cluster.csv", row.names = FALSE)

# ----------------------------
# 15.5 Country-level map
# ----------------------------
europe_countries <- gisco_get_countries(year = 2020, epsg = 3035, resolution = "20")

map_country_all <- europe_countries %>%
  left_join(country_clusters, by = c("CNTR_ID" = "country")) %>%
  mutate(cluster_name = fct_explicit_na(cluster_name, na_level = "Unknown"))

p_country_map <- ggplot(map_country_all) +
  geom_sf(aes(fill = cluster_name), color = "white", linewidth = 0.25) +
  scale_fill_manual(values = c(cluster_colors, "Unknown" = "grey90"), drop = FALSE) +
  labs(title = paste("Country Clusters —", year_selected), fill = "Cluster") +
  theme_minimal() +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), legend.position = "bottom")

ggsave("images/map_country_clusters.png", p_country_map, width = 10, height = 7, dpi = 300)

# ----------------------------
# 15.6 Regional map (all NUTS-2)
# ----------------------------
nuts_regions <- gisco_get_nuts(year = 2016, nuts_level = 2, epsg = 3035, resolution = "10")

map_region_all <- nuts_regions %>%
  left_join(region_clusters, by = c("NUTS_ID" = "geo")) %>%
  filter(!is.na(cluster_name))

p_region_map <- ggplot(map_region_all) +
  geom_sf(aes(fill = cluster_name), color = "white", linewidth = 0.15) +
  scale_fill_manual(values = cluster_colors, drop = FALSE) +
  labs(title = paste("Regional Clusters —", year_selected), fill = "Cluster") +
  theme_minimal() +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), legend.position = "bottom")

ggsave("images/map_region_clusters.png", p_region_map, width = 10, height = 8, dpi = 300)

# ----------------------------
# 15.7 Regional map of Poland
# ----------------------------
map_poland <- map_region_all %>%
  filter(substr(NUTS_ID, 1, 2) == "PL")  # NUTS code starts with PL

p_poland <- ggplot(map_poland) +
  geom_sf(aes(fill = cluster_name), color = "white", linewidth = 0.15) +
  scale_fill_manual(values = cluster_colors, drop = FALSE) +
  labs(title = paste("Poland Regional Clusters —", year_selected), fill = "Cluster") +
  theme_minimal() +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), legend.position = "bottom")

ggsave("images/map_poland_clusters.png", p_poland, width = 8, height = 10, dpi = 300)

# ==================================================
# 16. Cluster Characterization Plots
# ==================================================
# ----------------------------
# 16.1 Boxplots of PCA scores by cluster
# ----------------------------
plot_pc <- function(df, pc, y_label){
  ggplot(df, aes(x = cluster_name, y = !!sym(pc), fill = cluster_name)) +
    geom_boxplot(outlier.shape = NA) +
    geom_jitter(width = 0.2, alpha = 0.5) +
    scale_fill_manual(values = cluster_colors) +
    theme_minimal() +
    labs(title = paste("Cluster comparison:", y_label),
         x = "Cluster", y = y_label) +
    theme(legend.position = "none")
}

cluster_box_data <- bind_cols(cluster_kmeans, cluster_pca)

p_list <- lapply(pc_names, function(pc) plot_pc(cluster_box_data, pc, pc))
p_box_all <- wrap_plots(p_list, ncol = 2)  # patchwork layout
ggsave("images/cluster_pca_boxplots.png", p_box_all, width = 12, height = 8, dpi = 300)

# ----------------------------
# 16.2 Parallel coordinates plot
# ----------------------------
cluster_plot_data <- cluster_box_data %>%
  group_by(cluster_name) %>%
  summarise(across(all_of(pc_names), mean), .groups = "drop")

p_parallel <- ggparcoord(cluster_plot_data,
                         columns = 2:ncol(cluster_plot_data),
                         groupColumn = 1,
                         scale = "uniminmax") +
  scale_color_manual(values = cluster_colors) +
  theme_minimal() +
  labs(title = "Parallel Coordinates — Cluster Profiles (PCA)",
       x = "PCA Dimension", y = "Scaled Value")

ggsave("images/cluster_parallel_coordinates.png", p_parallel, width = 10, height = 6, dpi = 300)

# ----------------------------
# 16.3 Radar chart
# ----------------------------
radar_data <- cluster_plot_data %>% column_to_rownames("cluster_name")
radar_data <- rbind(max = apply(radar_data, 2, max),
                    min = apply(radar_data, 2, min),
                    radar_data)

png("images/cluster_radar_chart.png", width = 800, height = 600)
radarchart(radar_data,
           axistype = 1,
           pcol = cluster_colors,
           pfcol = scales::alpha(cluster_colors, 0.3),
           plwd = 2,
           cglcol = "grey",
           axislabcol = "grey",
           vlcex = 0.8,
           title = "Radar Chart — Cluster Profiles (PCA)")
dev.off()

# ==================================================
# 17. SPCA-based Outlier Detection
# ==================================================
pca_scores_df <- bind_cols(cluster_kmeans, cluster_pca)

# Identify outliers (5% tails for first two PCs)
outliers_pca <- pca_scores_df %>%
  filter(
    Socioeconomic_development_and_inclusion < quantile(Socioeconomic_development_and_inclusion, 0.05) |
      Socioeconomic_development_and_inclusion > quantile(Socioeconomic_development_and_inclusion, 0.95) |
      Labour_productivity_vs_health_and_human_capital < quantile(Labour_productivity_vs_health_and_human_capital, 0.05) |
      Labour_productivity_vs_health_and_human_capital > quantile(Labour_productivity_vs_health_and_human_capital, 0.95)
  )

# ----------------------------
# 17.1 Scatterplot highlighting outliers
# ----------------------------
p_outliers <- ggplot(pca_scores_df, aes(x = Socioeconomic_development_and_inclusion,
                                        y = Labour_productivity_vs_health_and_human_capital,
                                        color = cluster_name)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_point(data = outliers_pca, shape = 21, color = "black", fill = NA, size = 4, stroke = 1.2) +
  geom_text_repel(data = outliers_pca, aes(label = geo), size = 3, max.overlaps = 10) +
  scale_color_manual(values = cluster_colors) +
  theme_minimal() +
  labs(title = "Clusters with Outliers Highlighted (PCA)",
       x = "Socioeconomic Development & Inclusion",
       y = "Labour Productivity vs Health/Human Capital")

ggsave("images/outliers_scatter_pca.png", p_outliers, width = 8, height = 6, dpi = 300)

# ==================================================
# 18. Temporal Analysis (2015-2020) using 2015 PCA & Clusters
# ==================================================
years_to_analyze <- 2015:2020

cluster_centroids_2015 <- cluster_pca %>%
  mutate(cluster = km_res$cluster) %>%
  group_by(cluster) %>%
  summarise(across(all_of(pc_names), mean), .groups = "drop")

cluster_names_2015 <- c(
  "Highly_developed_and_socially_inclusive_regions",
  "Income-led_growth_regions",
  "Unevenly_developed_and_socially_excluded_regions"
)

temporal_list <- list()
for(yr in years_to_analyze){
  temp_year <- build_year_data(
    merged_data = cluster_data_all,
    year = yr,
    scaling_params = scaling_params,
    pca_rotation = pca_res$rotation[, 1:5],
    cluster_centroids = cluster_centroids_2015,
    cluster_names = cluster_names_2015
  )
  
  df_temp <- temp_year$pca %>%
    mutate(geo = temp_year$data$geo,
           country = temp_year$data$country,
           time = yr)
  
  temporal_list[[as.character(yr)]] <- df_temp
}
temporal_df <- bind_rows(temporal_list)

# ----------------------------
# 18.1 Temporal evolution of clusters
# ----------------------------
cluster_counts <- temporal_df %>%
  group_by(time, cluster_name) %>%
  summarise(n_regions = n(), .groups = "drop")

p_cluster_counts <- ggplot(cluster_counts, aes(x = time, y = n_regions, color = cluster_name)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  scale_color_manual(values = cluster_colors) +
  theme_minimal() +
  labs(title = "Temporal Evolution of Clusters (2015 PCA space)",
       x = "Year", y = "Number of Regions", color = "Cluster")

ggsave("images/temporal_cluster_counts.png", p_cluster_counts, width = 10, height = 6, dpi = 300)

# ----------------------------
# 18.2 Animated PCA evolution
# ----------------------------
pca_anim <- ggplot(temporal_df, aes(
  x = Socioeconomic_development_and_inclusion,
  y = Labour_productivity_vs_health_and_human_capital,
  color = cluster_name,
  group = geo
)) +
  geom_point(size = 2, alpha = 0.7) +
  scale_color_manual(values = cluster_colors) +
  theme_minimal() +
  labs(title = "PCA Cluster Evolution: Year {frame_time}",
       x = "Socioeconomic Development & Inclusion",
       y = "Labour Productivity vs Health/Human Capital",
       color = "Cluster") +
  transition_time(time) +
  ease_aes("linear") +
  shadow_mark(alpha = 0.2, size = 0.5)

pca_anim_rendered <- animate(
  pca_anim,
  renderer = gifski_renderer(loop = TRUE),
  width = 800, height = 600, res = 150,
  duration = 10
)

anim_save(file.path("images", "temporal_pca_evolution.gif"), animation = pca_anim_rendered)

# ----------------------------
# 18.3 Temporal cluster summary table
# ----------------------------
temporal_summary <- temporal_df %>%
  group_by(time, cluster_name) %>%
  summarise(across(Socioeconomic_development_and_inclusion:GDP_intensity_vs_household_and_human_capital, mean), .groups = "drop")

write.csv(temporal_summary, file.path("images", "temporal_cluster_summary.csv"), row.names = FALSE)

# ==================================================
# 18.4 Temporal evolution of individual PCA dimensions (robust)
# ==================================================

# Automatically detect PCA columns: numeric, excluding identifiers
exclude_cols <- c("geo", "country", "time", "cluster_name")
pca_dims <- temporal_df %>%
  select(where(is.numeric)) %>%
  select(-any_of(exclude_cols)) %>%
  colnames()

# Check what columns are used as PCA
print(pca_dims)

# Pivot long for plotting
temporal_long <- temporal_df %>%
  pivot_longer(cols = all_of(pca_dims),
               names_to = "PCA_dimension",
               values_to = "score")

dimension_plots <- list()

for(dim_name in pca_dims){
  p <- temporal_long %>%
    filter(PCA_dimension == dim_name) %>%
    ggplot(aes(x = time, y = score, color = cluster_name)) +
    geom_line(aes(group = geo), alpha = 0.2) +
    geom_smooth(aes(group = cluster_name), method = "loess", se = FALSE, size = 1.2) +
    scale_color_manual(values = cluster_colors) +
    theme_minimal() +
    labs(title = paste("Temporal Evolution —", dim_name),
         x = "Year", y = "PCA Score", color = "Cluster")
  
  dimension_plots[[dim_name]] <- p
  ggsave(file.path("images", paste0("temporal_", dim_name, ".png")), p, width = 10, height = 6, dpi = 300)
}

# ==================================================
# 18.5 Temporal evolution of cluster centroids
# ==================================================
cluster_centroids_over_time <- temporal_df %>%
  group_by(time, cluster_name) %>%
  summarise(across(all_of(pca_dims), mean), .groups = "drop")

p_centroids <- cluster_centroids_over_time %>%
  pivot_longer(cols = all_of(pca_dims),
               names_to = "PCA_dimension", values_to = "score") %>%
  ggplot(aes(x = time, y = score, color = cluster_name)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  facet_wrap(~ PCA_dimension, scales = "free_y") +
  scale_color_manual(values = cluster_colors) +
  theme_minimal() +
  labs(title = "Temporal Evolution of Cluster Centroids (All PCA dimensions)",
       x = "Year", y = "Mean PCA Score", color = "Cluster")

ggsave(file.path("images", "temporal_cluster_centroids.png"), p_centroids, width = 12, height = 8, dpi = 300)

# ==================================================
# 18.6 Heatmap of PCA dimensions per cluster over time
# ==================================================
p_heatmap <- cluster_centroids_over_time %>%
  pivot_longer(cols = all_of(pca_dims),
               names_to = "PCA_dimension", values_to = "score") %>%
  ggplot(aes(x = time, y = PCA_dimension, fill = score)) +
  geom_tile(color = "white") +
  facet_wrap(~ cluster_name) +
  scale_fill_viridis(option = "C") +
  theme_minimal() +
  labs(title = "Heatmap: PCA Scores per Cluster over Time",
       x = "Year", y = "PCA Dimension", fill = "Score")

ggsave(file.path("images", "temporal_pca_heatmap.png"), p_heatmap, width = 12, height = 8, dpi = 300)

# ==================================================
# 18.7 Distribution plots of clusters over time
# ==================================================
p_dist <- temporal_long %>%
  ggplot(aes(x = score, fill = cluster_name)) +
  geom_density(alpha = 0.4) +
  facet_wrap(~ PCA_dimension, scales = "free") +
  scale_fill_manual(values = cluster_colors) +
  theme_minimal() +
  labs(title = "Distribution of PCA Scores per Cluster over Time",
       x = "PCA Score", y = "Density", fill = "Cluster")

ggsave(file.path("images", "temporal_cluster_distribution.png"), p_dist, width = 12, height = 8, dpi = 300)

# ==================================================
# 18.8 Summary: Number of regions changing clusters
# ==================================================
region_cluster_change <- temporal_df %>%
  select(geo, time, cluster_name) %>%
  pivot_wider(names_from = time, values_from = cluster_name)

region_cluster_change$change_count <- apply(region_cluster_change[,-1], 1,
                                            function(x) sum(diff(as.numeric(factor(x, levels = cluster_names_labels))) != 0))

p_changes <- ggplot(region_cluster_change, aes(x = change_count)) +
  geom_bar(fill = "#1b9e77") +
  theme_minimal() +
  labs(title = "Number of Cluster Changes per Region",
       x = "Number of Cluster Changes", y = "Count of Regions")

ggsave(file.path("images", "temporal_cluster_changes.png"), p_changes, width = 10, height = 6, dpi = 300)

# ==================================================
# 18.9 Animated centroids per PCA dimension
# ==================================================
p_centroids_anim <- cluster_centroids_over_time %>%
  pivot_longer(cols = all_of(pca_dims),
               names_to = "PCA_dimension", values_to = "score") %>%
  ggplot(aes(x = PCA_dimension, y = score, color = cluster_name, group = cluster_name)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  scale_color_manual(values = cluster_colors) +
  theme_minimal() +
  labs(title = "Animated Cluster Centroids: Year {frame_time}",
       x = "PCA Dimension", y = "Mean PCA Score") +
  transition_time(time) +
  ease_aes("linear")

p_centroids_rendered <- animate(
  p_centroids_anim,
  renderer = gifski_renderer(loop = TRUE),
  width = 800, height = 600, res = 150,
  duration = 10
)

anim_save(file.path("images", "temporal_centroids_animation.gif"), animation = p_centroids_rendered)

# ==================================================
# 18.10 Animated Europe map: regional clusters over time (robust)
# ==================================================

# ----------------------------
# 0. Prepare map_region_temporal
# ----------------------------
map_region_temporal <- temporal_df %>%
  select(geo, time, cluster_name) %>%
  left_join(
    nuts_regions %>% select(NUTS_ID, geometry),
    by = c("geo" = "NUTS_ID")
  ) %>%
  st_as_sf() %>%
  st_cast("MULTIPOLYGON") %>%          # POLYGON / GEOMETRYCOLLECTION -> MULTIPOLYGON
  filter(!st_is_empty(geometry)) %>%   # remove empty geometries
  distinct(geo, time, .keep_all = TRUE) %>%
  mutate(
    cluster_name = factor(cluster_name, levels = names(cluster_colors)),
    cluster_name = fct_explicit_na(cluster_name, na_level = "Unassigned")
  )

# ----------------------------
# 1. Create ggplot animation
# ----------------------------
p_region_anim <- ggplot(map_region_temporal) +
  geom_sf(aes(fill = cluster_name, group = geo), color = "white", linewidth = 0.15) +
  scale_fill_manual(values = c(cluster_colors, "Unassigned" = "#d3d3d3")) +
  labs(title = "Regional Clusters — {closest_state}", fill = "Cluster") +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    legend.position = "bottom"
  ) +
  transition_states(
    states = time,
    transition_length = 50,
    state_length = 100,
    wrap = FALSE
  ) +
  ease_aes('linear')

# ----------------------------
# 2. Render GIF safely
# ----------------------------
n_frames <- length(unique(map_region_temporal$time))

p_region_anim_rendered <- animate(
  p_region_anim,
  nframes = length(unique(map_region_temporal$time)) * 10,
  width = 1000,
  height = 900,
  res = 120,
  renderer = gifski_renderer()  # NO path here
)

# Save explicitly
anim_save("images/animated_europe_clusters.gif", animation = p_region_anim_rendered)

# ==================================================
# 19. Country-level cluster change over time
# ==================================================
temporal_df <- temporal_df %>%
  mutate(country = substr(geo, 1, 2))  # country code

country_cluster_majority <- temporal_df %>%
  group_by(country, time, cluster_name) %>%
  summarise(n_regions = n(), .groups = "drop") %>%
  group_by(country, time) %>%
  slice_max(n_regions, n = 1, with_ties = TRUE) %>%
  ungroup()

country_cluster_excel <- country_cluster_majority %>%
  select(country, time, cluster_name) %>%
  pivot_wider(names_from = time, values_from = cluster_name)

write.xlsx(country_cluster_excel,
           file = "outputs/country_clusters_over_time.xlsx",
           overwrite = TRUE)
print(country_cluster_excel)

# Prepare country geometries
nuts_regions_country <- nuts_regions %>%
  mutate(country = substr(NUTS_ID, 1, 2)) %>%
  group_by(country) %>%
  summarise(geometry = st_union(geometry), .groups = "drop")

# Join majority cluster data with country geometries
country_map <- country_cluster_majority %>%
  left_join(nuts_regions_country, by = "country") %>%
  st_as_sf() %>%
  group_by(country) %>%
  mutate(year_index = as.numeric(factor(time, levels = sort(unique(time))))) %>%
  ungroup()

# Plot country-level cluster evolution
p_country_change <- ggplot() +
  geom_sf(data = country_map, aes(fill = cluster_name), color = "white", linewidth = 0.2) +
  geom_sf(data = st_centroid(country_map), 
          aes(fill = cluster_name),
          shape = 22, color = "black", size = 4, alpha = 0.8) +
  scale_fill_manual(values = cluster_colors) +
  theme_minimal() +
  labs(
    title = "Country-Level Cluster Evolution (2015–2020)",
    fill = "Cluster"
  ) +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  )

ggsave("images/country_cluster_evolution.png",
       p_country_change,
       width = 14, height = 8, dpi = 300)