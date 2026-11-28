# OLA 5 - Automatisk dataindsamling

setwd("/home/ubuntu/OLA-5")

cat("Start:", format(Sys.time()), "UTC\n")

# Indsamling af data
source("scraping.R")

# Lagring i MySQL
source("database.R")

cat("Afsluttet:", format(Sys.time()), "UTC\n")
