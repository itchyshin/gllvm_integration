# Environment: Cluster, interactive session
#
# AIM: Extract estimates of all models
# OUTPUT: A summary table of model estimates
# 
# This file needs to be pushed to git and pulled locally for next steps (in glmmlv_simulations/scripts/ folder)
#
#

rm(list = ls())
library('data.table')
library('MASS')
library('glmmTMB')
library("doParallel") 