#!/bin/bash

#SBATCH --job-name=collate           # Job name
#SBATCH --partition=haswell           # Partition/Queue name
#SBATCH --mail-type=END,FAIL          # Mail events
#SBATCH --mail-user=john.brothers@maine.edu   # Where to send mail
#SBATCH --ntasks=1                    # Run a single task
#SBATCH --cpus-per-task=1             # Run with 1 threads
#SBATCH --mem=10gb                    # Job memory request
#SBATCH --time=1:00:00               # Time limit hrs:min:sec
#SBATCH --output=collate_%j.log          # Standard output and error log
#SBATCH --export=ALL

module load gnu12/12.2.0
module load R/4.4.1
Rscript ./processes/collate_hpc.R

echo " collation job complete"