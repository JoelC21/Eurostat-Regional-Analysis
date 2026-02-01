Eurostat Multi-Year Regional Clustering Analysis
Overview

This R project performs a multi-year, multi-indicator analysis of European regions (NUTS-2) using Eurostat datasets. The workflow includes:

Data import, cleaning, and missing value imputation

Data transformation, scaling, and derived variable computation

Dimensionality reduction using Principal Component Analysis (PCA)

Clustering (K-means, Hierarchical, PAM) and cluster characterization

Mapping clusters at country and regional levels

Temporal analysis and association rule mining

The goal is to uncover patterns of socioeconomic development, social inclusion, and inequality across European regions.

Folder Structure
project/
│
├─ data/                        # Raw Eurostat TSV datasets
│   ├─ gdp.tsv
│   ├─ disposable_income.tsv
│   ├─ employment_rate.tsv
│   ├─ unemployment_rate.tsv
│   ├─ poverty_rate.tsv
│   ├─ households_with_internet.tsv
│   ├─ life_expectancy.tsv
│   ├─ tertiary_education_attainment.tsv
│   ├─ material_deprivation.tsv
│   └─ risk_poverty_social_exclusion.tsv
│
├─ images/                      # Generated plots and charts
│
├─ outputs/                     # CSV/Excel outputs (e.g., PCA loadings, clusters, rules)
│
├─ scripts/                     # Helper scripts
│   ├─ clustering_and_dim_redu.R
│   └─ association_rules_analysis.R
│
└─ main_analysis.R              # Main R script

Dependencies

The project relies on the following R packages:

Data handling & cleaning: tidyverse, readr, reshape2, dplyr, forcats
Missing value imputation: VIM
Visualization: ggplot2, patchwork, viridis, RColorBrewer, ggrepel, fmsb
Clustering & PCA: cluster, clustertend, factoextra, GGally
Animation & plotting enhancements: gganimate, gifski, transformr
Geospatial: sf, giscoR
Excel output: openxlsx, writexl
Association rules: arules, arulesViz, here

Install missing packages with:

install.packages(c(
  "tidyverse", "readr", "reshape2", "dplyr", "forcats",
  "VIM", "ggplot2", "patchwork", "viridis", "RColorBrewer", "ggrepel", "fmsb",
  "cluster", "clustertend", "factoextra", "GGally",
  "gganimate", "gifski", "transformr", "sf", "giscoR",
  "openxlsx", "writexl", "arules", "arulesViz", "here"
))

Workflow
1. Data Import

TSV Eurostat datasets are imported into original_datasets.

Data dimensions, duplicates, and basic summaries are checked.

2. Year Selection

best_year() identifies the reference year with maximum indicator coverage.

3. Data Cleaning & Pivot

clean_numeric() standardizes numeric values.

clean_pivot() reshapes datasets to long format and retains only valid regions.

4. Aggregation & Merging

Values aggregated by geographic unit and year.

Datasets merged into cluster_data_all for multi-year analysis.

5. Missing Values

Summary statistics, bar plots, and heatmaps visualize missing data by variable and region.

6. Imputation

KNN imputation with median fallback applied to reference year.

7. Derived Variables

Log-transform: GDP and disposable income

Labour efficiency: employment_rate / (employment_rate + unemployment_rate)

8. Scaling

Selected variables standardized.

Scaling parameters saved for consistent multi-year projections.

9. PCA

PCA performed on scaled variables.

Scree plot, variable contributions, and individual loadings examined.

Top 5 PCs retained and interpreted as:

Socioeconomic development and inclusion

Labour productivity vs health and human capital

Income and output with social inequality

Income-driven vs education-based wellbeing

GDP intensity vs household and human capital

10. Correlation & Clustering Tendency

Correlation matrix computed.

Hopkins statistic used to assess clusterability.

11. Optimal Clusters

Elbow and silhouette methods determine optimal k.

k_opt = 3 selected.

12. Multi-Year Data Function

build_year_data() prepares data for any year: filters, imputes, derives variables, scales, projects PCA, and assigns clusters.

13. Clustering (Single Year)

K-means, Hierarchical (Ward), and PAM applied.

Silhouette plots generated.

Clusters consistently named and colored.

14. Cluster Profiles

Mean PCA scores summarized per cluster.

Visualized via radar charts, bar plots, heatmaps, boxplots, and parallel coordinates.

15. Mapping

Country-level clusters (majority vote) and NUTS-2 regional clusters.

Maps generated for Europe, all regions, and Poland.

Outputs
Images (images/)

Missing values: na_per_variable.png, na_heatmap_regions.png

PCA: pca_scree_plot.png, pca_variable_contributions.png, pca_individual_loadings.png

Cluster selection: elbow_method_pca.png, silhouette_method_pca.png

Cluster visualizations: kmeans_clusters_pca.png, hierarchical_dendrogram.png

Cluster profiles: cluster_profiles_radar.png, cluster_profiles_bar.png, cluster_profiles_heatmap.png

Maps: map_country_clusters.png, map_region_clusters.png, map_poland_clusters.png

Cluster comparison: cluster_pca_boxplots.png, cluster_parallel_coordinates.png, cluster_radar_chart.png

CSVs (outputs/)

PCA loadings: pca_loadings.csv

Countries per cluster: countries_per_cluster.csv

Regions per cluster: regions_per_cluster.csv

Association Rules Outputs

CSV & Excel: association_rules_named.csv, association_rules_named.xlsx, rules_Region_to_PC.csv

Plots: rules_top_table.png, rules_top10_support.png, rules_scatter.png, rules_graph.png, rules_temporal_trends.png

Usage

Place Eurostat TSV files in data/.

Run main_analysis.R sequentially.

Review plots and outputs in images/ and outputs/.

For multi-year projections:

next_year_results <- build_year_data(
  merged_data = cluster_data_all,
  year = 2022,
  scaling_params = scaling_params,
  pca_rotation = pca_res$rotation[, 1:5],
  cluster_centroids = as.matrix(cluster_means[, pc_names]),
  cluster_names = cluster_names_labels
)


For association rule mining:

Run clustering_and_dim_redu.R first.

Then run association_rules_analysis.R.

Notes

NUTS-2 regional mapping requires sf and giscoR.

Results are reproducible with set.seed(1).

Missing indicators are imputed using KNN, then median by country.

PCA and clustering assume consistent Eurostat column naming (years as numeric strings).

Thresholds for support, confidence, and rule lengths in association rules are safe defaults and adjustable.