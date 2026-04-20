# Environment: Cluster, interactive session
#
# AIM: Update submit_array.sh and sim_job.sh to run models in a batch script. Currently written only for 1_run_models.R script
#
# 
# Use interactively to avoid having to commit/push/pull
#
#
#' [If parallel (e.g., increasing number of CPUs) on cluster doesn't work]
#' [We can redesign our scenario grid. Will end up with far more scenario files but maybe that's ok]

rm(list = ls())
library("data.table")
# 
# # For adding chunks for cluster. 
# dynoChunker <- function(total_len, no_per_chunk = 50){
#   
#   chunks <- rep(seq(1:ceiling(total_len/no_per_chunk)), 
#                 no_per_chunk)
#   
#   chunks <- chunks[1:total_len]
#   #guide[, .(n = .N), by = chunk]
#   
#   return(chunks)
# }

updateArray <- function(sh_path,
                        no_jobs){
  
  if(!file.exists(sh_path)){
    print("File does not exist!")
  }else{
    submit_array.script <- readLines(sh_path)
    original_formula <- submit_array.script[grepl("max_formulas=", submit_array.script)]
    forms <- paste0("max_formulas=",  no_jobs)
    submit_array.script.mod <- gsub(original_formula, forms, submit_array.script)
    submit_array.script.mod
    writeLines(submit_array.script.mod, sh_path)
    print("Job array updated")
  }
  
}

updateJob <- function(job_path,
                      gb,
                      time,
                      ntasks=1){
  
  if(sum(gregexpr(":", time, fixed=TRUE)[[1]] > 0) != 2){
    print("ERROR: time should be h:m:s format. E.g., '4:00:00'")
  }else if(!file.exists(job_path)){
    print("ERROR: File does not exist!")
    
  }else{
    job.script <- readLines(job_path)
    
    # gb:
    original_slurm <- job.script[grepl("#SBATCH --mem-per-cpu=", job.script)]
    new_slurm <- paste0("#SBATCH --mem-per-cpu=",  gb)
    job.script.mod <- gsub(original_slurm, new_slurm, job.script)
    
    # time:
    original_slurm <- job.script.mod[grepl("#SBATCH --time ", job.script.mod)]
    new_slurm <- paste0("#SBATCH --time ",  time)
    job.script.mod2 <- gsub(original_slurm, new_slurm, job.script.mod)
    
    # ntasks:
    original_slurm <- job.script.mod[grepl("#SBATCH --ntasks", job.script.mod)]
    new_slurm <- paste0("#SBATCH --ntasks=",  ntasks)
    job.script.mod3 <- gsub(original_slurm, new_slurm, job.script.mod2)
    
    writeLines(job.script.mod3, job_path)
    print("Job script updated")
  }
  
}

redo <- FALSE
if(redo){
  done <- list.files("data/finished/", full.names = T)
  file.rename(from = done,
              to = gsub("finished", "to_run", done))
  file.exists(gsub("finished", "to_run", done))
  
  file.remove(list.files("model_diagnostics/", full.names = T))
  file.remove(list.files("models/", full.names = T))
}


# Round 1 -----------------------------------------------------------------
# Load data ---------------------------------------------------------------

scenarios <- list.files("data/to_run/", full.names = T)
# scenarios
length(scenarios)

# >>> Test required allocation --------------------------------------------

updateArray(sh_path = "submit_array.sh",
            no_jobs = 1)

updateJob(job_path = "sim_job.sh",
          gb = "3gb", # let's start small just to make sure the parallel syntax works
          time = "8:00:00",
          ntasks = 10)

# Many models will fail. But hopefully we can get a bunch done.

# 33078550 ejlundgr def-snakagaw behavioral_syn  PD      10:00     1    1        N/A     50M  (None) 

# >>> Check outputs -------------------------------------------------------

diagnostics <- list.files("model_diagnostics", full.names = T)

check <- lapply(diagnostics[sample(1:length(diagnostics), 100)], readRDS) |> rbindlist()
check
