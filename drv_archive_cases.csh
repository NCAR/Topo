#!/bin/csh
#PBS -N topoarch

### Charging account
#PBS -A P93300042
### One CPU; this is I/O bound, not compute bound
#PBS -l select=1:ncpus=1:mem=8GB
### rsync + byte-for-byte verify of several hundred GB takes hours
#PBS -l walltime=03:00:00
### casper, which is where /glade/campaign is mounted
#PBS -q casper
### Join output and error streams into single file
#PBS -j oe

cd /glade/work/juliob/Topo/NCARTopoJTB-fire

# DRY RUN: comment out the line below and uncomment the --commit line when the
# dry-run output looks right. The script refuses to touch any case modified in
# the last 30 minutes, so an in-flight run cannot be archived by accident.

#./archive_cases.py --list cases_to_archive.txt
#./archive_cases.py --list cases_to_archive.txt --commit

# Faster but weaker verification (size+mtime instead of byte-for-byte):
./archive_cases.py --list cases_to_archive_01.txt --commit --verify quick --ignore-running-jobs
