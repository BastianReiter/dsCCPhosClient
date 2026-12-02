
#===============================================================================
#
# --- PERFORMANCE TEST ---
#
#===============================================================================


library(dsCCPhosClient)
library(dsFredaClient)
#library(FredaGUI)
library(dsBaseClient)
library(tidyverse)
library(assertthat)
#library(dsTidyverseClient)

# Set project-specific working directory
setwd("/home/coder/work/PerformanceTest")

# Automatically print DataSHIELD errors
options(datashield.errors.print = TRUE)

# Read in CCP site specifications
ServerSpecifications <- read.csv(file = "/home/coder/work/Projects/PanCancerDFCI/ServerSpecifications.csv")

# Filtering for sites that work
# ServerSpecifications <- ServerSpecifications %>%
#                           filter(!(ServerName %in% c("Hamburg", "Hannover", "MunichTU", "MunichLMU", "Ulm")))

ServerSpecifications <- ServerSpecifications %>%
  filter(!(ServerName %in% c("Hamburg", "MunichTU", "Wuerzburg")))

Test <- dsFredaClient::RunPerformanceTest(ServerSpecifications = ServerSpecifications,
                                          Module = "CCP",
                                          ScenarioA.Runs = 0,
                                          ScenarioA.ServerCount = nrow(ServerSpecifications),
                                          ScenarioA.SampleSizes = c(125, 250, 500, 1000, 2000),
                                          ScenarioA.SampleSizes.Shuffle = TRUE,
                                          ScenarioB.Runs = 10,
                                          ScenarioB.SequenceServerCount = 1:nrow(ServerSpecifications),
                                          ScenarioB.SampleSize = 500,
                                          CreateLogFiles = TRUE,
                                          DS.async = TRUE)

