#!/bin/bash

# OLA 5 - Automatisk dataindsamling

set -e

cd /home/ubuntu/ola5

# Gem output og fejl i logfil
exec >> /home/ubuntu/ola5/bilbasen.log 2>&1

echo "========================================"
echo "Start: $(date -u)"

trap 'echo "FEJL: $(date -u)"' ERR

# Dataindsamling
/usr/bin/Rscript bilbasen_scraper.R

# Lagring i MySQL
/usr/bin/Rscript bilbasen_database.R

echo "Succes: $(date -u)"
echo "========================================"
