#!/bin/bash
# Runs the study tasks (see study.R) with at most 4 R processes, waiting before each task while the load average is
# above 16. Finished (task, arm) results are skipped, so rerunning resumes. Touch results/STOP to stop launching.
W=/home/kapelner/workspace/bartMachine/.agent_work/depth_prior
OUT=$W/results/raw; mkdir -p $OUT $W/results/logs
Rscript $W/scripts/study.R NA order > $W/results/task_order.txt
xargs -P 4 -I{} sh -c "[ -e $W/results/STOP ] && exit 0; bash $W/scripts/wait_load.sh; Rscript $W/scripts/study.R {} $OUT >> $W/results/logs/task_{}.txt 2>&1" < $W/results/task_order.txt
echo finished
