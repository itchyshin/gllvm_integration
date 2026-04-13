# Environment: Cluster, interactive session
#
# AIM: Compare AIC of all models per scenario_id
# OUTPUT: A summary table of model performance & a list of 'final' models.
# 
# Next step is to rerun these final models with REML = TRUE
#
#

rm(list = ls())
library('data.table')
library('MASS')
library('glmmTMB')
library("doParallel") 