#!/bin/sh

# SLURM commands:

#SBATCH --account=def-snakagaw
#SBATCH --job-name=job
#SBATCH --mail-user=ejlundgr@fir.alliancecan.ca
#SBATCH --mail-type=FAIL,END
#SBATCH --ntasks=10
#SBATCH --mem-per-cpu=500M
#SBATCH --time 2:00:00
#SBATCH --output=outfiles/sim_job_%j.out

module load gcc/13.3 r/4.5.0  
# Export node names
export NODESLIST=$(echo $(srun hostname | cut -f 1 -d '.'))
R -f 1_run_models.R $i >logs/log_"$i".txt
