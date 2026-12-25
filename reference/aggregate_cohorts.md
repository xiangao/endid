# Aggregate cohort-level results

Say the first cohort has 20 treated and the second has 80. For the ATT
we would give the second cohort four times as much weight. We use the
same n_treated weights for the QTE and combine the bootstrap vectors for
inference.

## Usage

``` r
aggregate_cohorts(cohort_results, quantiles, nboot)
```

## Arguments

- cohort_results:

  List of per-cohort result lists.

- quantiles:

  Numeric vector of quantiles.

- nboot:

  Number of bootstrap replications.

## Value

List with att_overall and qte.
