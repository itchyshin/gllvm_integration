#!/bin/sh

# SLURM commands:

#SBATCH --account=def-snakagaw
#SBATCH --job-name=job
#SBATCH --mail-user=ejlundgr@fir.alliancecan.ca
#SBATCH --mail-type=FAIL,END
#SBATCH --cpus-per-task 1
#SBATCH --mem-per-cpu=500M
#SBATCH --time 2:00:00
#SBATCH --output=outfiles/sim_job_%j.out

module load gcc/13.3 r/4.5.0  

Rscript 1_run_models.R $i >logs/log_"$i".txt
