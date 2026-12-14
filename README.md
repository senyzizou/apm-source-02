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

The regional collection runs daily at 10:15 Europe/Berlin. Each reference
address has a stable site ID. The collector confirms the address and warehouse
in a fresh guest session, rechecks the binding during collection and before
publication, and maintains at least 10.1 seconds between retailer requests.
A new warehouse assignment needs independent confirmation in a second session.
The archive records the actual and prior warehouse IDs for each site and day.
When distinct addresses share a warehouse, each address keeps its own capture.
The restricted daily summary identifies the shared warehouse and site IDs.

The Actions secret `FP_REGIONAL_SITES` provides the private address register,
including `site_id`, `historical_warehouse_id`, the last confirmed
`warehouse_id` and the GISD fields. `FP_REGIONAL_ENABLED` selects the regional
schedule. A same-day `collect` dispatch can target a single site via the
`site` input. The job restores verified captures before repeating collection.
HTTP access blocks stop the regional run.

For regional analysis, `fp_geo_panel()` verifies the archive, response journal
and address binding before returning a panel with `site_id`. Use the site ID
with the date and SKU as the observation key. The function also accepts a
verified local site receipt from a restored outage archive when there is no
cloud receipt for that site-day. Legacy warehouse restores and the existing
classification rules remain available.

## Offline tests

With the pinned packages installed, run the [release check](scripts/check_release.R)
and the [synthetic test scripts](tests/). These checks run offline.

## Data availability

The public repository contains the analysis code and synthetic test inputs.
Original captures and research datasets are held in a restricted archive.
