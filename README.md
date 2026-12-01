# Retail Alcohol Price Monitoring

## Research objective

This project collects online beverage offers to support reproducible research
on retail prices and product assortments.

## Methodology

Collection retains non-alcoholic products. The primary analysis includes
eligible products with alcohol by volume (ABV) strictly above 0.5%. The
sensitivity analysis uses an inclusive threshold of 0.5%. Each applies its
corresponding analysis-readiness criteria. Standardized prices are expressed
in euros per 10 g of pure alcohol.

## Implementation and reproducibility

The pipeline is implemented in R 4.6.0. Package versions are pinned in the
[dependency inventory](preparation/config/ubuntu_packages.csv). Documented
corrections apply to the relevant product version from their recorded effective
date. Original observations and earlier analyses are preserved.

## Offline tests

With the pinned packages installed, run the [release check](scripts/check_release.R)
and the [synthetic test scripts](tests/). These checks run offline.

## Data availability

The public repository contains the analysis code and synthetic test inputs.
Original captures and research datasets are held in a restricted archive.
