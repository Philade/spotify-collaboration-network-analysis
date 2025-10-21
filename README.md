# Spotify Artist Collaboration Network Analysis 🎵

This project explores the structure and dynamics of Spotify artist collaborations using Social Network Analysis (SNA) techniques in R.

## 🧠 Overview
I model a weighted, undirected network of 124 Spotify artists to analyse:
- Network structure (density, diameter, path length)
- Artist influence (degree, betweenness, closeness, eigenvector centrality)
- Genre-based homophily and cross-genre mixing
- Community formation and clustering

## 📊 Methods
The analysis was conducted in **R** using:
- `igraph` for network construction and metrics
- `ggplot2` for visualization
- Custom scripts for dyadicity and heterophilicity analysis

## 🖼️ Visualizations
See the `/figures` folder for:
- Figure 1: Centrality network
- Figure 2: Genre-based homophily and heterophilicity
- Figure 3: Fast-greedy community detection
- Figure 4: Edge-betweenness communities

## 📄 Report
The full analytical report (`/report/Spotify_Collaboration_Network_Report.pdf`) includes:
- Interpretation of metrics
- Discussion of community structures
- References in Harvard format

## 📂 File Structure
- `/scripts` → R scripts for preprocessing and analysis  
- `/data` → Input CSVs  
- `/figures` → Output visualizations  
- `/report` → Final report in PDF format  

## 📚 References
- Opsahl, T. & Panzarasa, P. (2009). *Clustering in weighted networks*, Social Networks, 31(2), 155–163.  
- McPherson, M., Smith-Lovin, L. & Cook, J.M. (2001). *Birds of a feather: Homophily in social networks*, Annual Review of Sociology, 27(1), 415–444.  
- Fortunato, S. (2010). *Community detection in graphs*, Physics Reports, 486(3–5), 75–174.

---

## 🚀 Reproducibility
Clone this repo and run the scripts in R:

```r
# 1. Install required packages
install.packages(c("igraph", "dplyr", "ggplot2", "rnaturalearth"))

# 2. Run analysis
source("scripts/Business Analytics Project.R")
source("scripts/Project pt1.R")