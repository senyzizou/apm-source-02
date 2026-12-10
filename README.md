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

The regional collection runs daily at 10:15 Europe/Berlin. It confirms each
configured warehouse in a fresh guest session and maintains at least 10.1
seconds between retailer requests across all sessions. The address register is
provided through the restricted `FP_REGIONAL_SITES` Actions secret. The
`FP_REGIONAL_ENABLED` Actions variable switches the cloud schedule from W36
to the regional roster. Collection receipts identify the warehouse. The
collector uses the existing price classification and W36 archive format.

The daily job validates and publishes each warehouse separately. A same-day
`collect` dispatch can target a single warehouse with the `warehouse` input
such as `W29`. Verified captures are restored from the archive and repeat
dispatches reuse those captures. HTTP access blocks stop the regional run.

## Offline tests

With the pinned packages installed, run the [release check](scripts/check_release.R)
and the [synthetic test scripts](tests/). These checks run offline.

## Data availability

The public repository contains the analysis code and synthetic test inputs.
Original captures and research datasets are held in a restricted archive.
