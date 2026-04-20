# Environment: Cluster, batch session
#
# AIM: Rerun all 'best' models
# OUTPUT: Models in the final_models directory
# 
# Next step is to compare estimates of these models with reality
#
#

rm(list = ls())
library('data.table')
library('MASS')
library('glmmTMB')
library("doParallel") 