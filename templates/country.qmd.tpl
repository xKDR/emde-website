---
title: "{{name}}"
---

```{r setup}
#| echo: false
#| message: false
#| warning: false
pacman::p_load(DBI, RSQLite, jsonlite, dplyr, ggplot2, scales, plotly, knitr)
source("../../R/db.R"); source("../../R/plots.R"); source("../../R/ui.R"); source("../../R/downloads.R")
LOGO <- "../../XKDRORGFILES/XKDR_Logomark_RGB_Full_Colour.png"
ISO3 <- "{{iso3}}"
con  <- err_con()
B    <- latest_build(con); bc <- bocpd_settings(con, B$build_id)
ctry <- country_row(con, ISO3); CCY <- ctry$ccy
regs <- setdiff(jsonlite::fromJSON(setting(con, B$build_id, "defaults.regressors", numeric = FALSE)), CCY)
st   <- status_all(con, B$build_id); st <- st[st$iso3 == ISO3, ]
reg  <- regimes_ccy(con, B$build_id, CCY)
bd   <- breaks_ccy(con, B$build_id, CCY)
rng  <- returns_range(con, CCY)
lvl  <- level_ccy(con, CCY, rng$start)
onl  <- online_ccy(con, CCY, bc$engine_version)
al   <- alerts_ccy(con, CCY)
rv   <- revisions_ccy(con, CCY)
numeraire <- setting(con, B$build_id, "defaults.numeraire", numeric = FALSE)
# the two downloadable tables are written next to the page from the database at render time
write.csv(regimes_display(reg, regs), paste0(ISO3, "_regimes.csv"), row.names = FALSE)
if (nrow(onl)) write.csv(onl[, setdiff(names(onl), "first_seen_build")], paste0(ISO3, "_online.csv"), row.names = FALSE)
make_country_downloads(con, B, ISO3)
```

```{r toolbar}
#| echo: false
#| message: false
#| results: asis
cat(page_toolbar(con, B, ISO3))
```

```{r status}
#| echo: false
#| results: asis
cat(status_text(st, al, bc))
```

The basket weights of the `r CCY` are estimated on weekly returns measured against the `r numeraire`, with the US dollar, the yen, the euro and sterling as the basket. Two procedures run on the same data: a retrospective dating that places the breaks between regimes with the whole sample in hand, and an online filter that, each week, gives the probability that a new regime has begun and watches the residual variance for a change in the width of the band. The [methodology](../../methods.qmd) page sets out both. Sample: `r format(rng$start)` to `r format(rng$end)`.

## `r CCY`/USD level

```{r levels}
#| echo: false
#| message: false
#| warning: false
#| column: page-right
plot_level(lvl, bd, paste0(CCY, "/USD rate"), LOGO)
```

The dashed lines are the dated breaks between regimes.

## Dated regimes

```{r breaks}
#| echo: false
#| message: false
#| warning: false
#| column: page-right
knitr::kable(regimes_display(reg, regs), digits = 3, format = "html", table.attr = 'class="table table-striped table-hover"',
             caption = "Basket weights, residual standard error and R² of each dated regime")
```

```{r note}
#| echo: false
#| results: asis
if (!is.na(ctry$note) && nzchar(ctry$note)) cat("*Note:*", ctry$note, "\n")
```

## Fit of the dated regimes

The two charts summarise the regression fitted to each dated regime. R² is the share of the variation in the currency's weekly return that the basket explains. RSE is the residual standard error, the square root of the residual variance, in percentage points per week: it is the width of the band around the fitted basket. Each regime is a horizontal step over its own span, and the dashed lines are the dated breaks between regimes.

### R²

```{r fit-r2}
#| echo: false
#| message: false
#| warning: false
#| column: page-right
plot_r2(reg, bd, LOGO)
```

### RSE

```{r fit-rse}
#| echo: false
#| message: false
#| warning: false
#| column: page-right
plot_rse(reg, bd, LOGO)
```

## Probability of a new regime

```{r prob-text}
#| echo: false
#| results: asis
cat(probability_text(onl, bc))
```

```{r prob}
#| echo: false
#| message: false
#| warning: false
#| column: page-right
if (nrow(onl)) plot_probability(onl, al, bd, bc, LOGO)
```

## Change in the variance

```{r var-text}
#| echo: false
#| results: asis
cat(variance_text(onl, bc))
```

```{r variance}
#| echo: false
#| message: false
#| warning: false
#| column: page-right
if (nrow(onl)) plot_variance(onl, al, bc, LOGO)
```

## Basket weights over time

The step function is the weight estimated for each dated regime. The smooth line is the online filter's posterior mean each week, which uses only the data up to that week. The dashed lines are the dated breaks between regimes.

```{r weights}
#| echo: false
#| message: false
#| warning: false
#| column: page-right
plot_weights_online(reg, onl, regs, bd, LOGO)
```

## Alert history

Alerts of both rules: the probability rule, which reports the most probable start of the new regime, and the variance rule, which reports the direction of the change and the window within which it is claimed to lie.

```{r alerts}
#| echo: false
#| results: asis
alerts_table(al, with_country = FALSE)
```

## Revision history

Each build re-dates the regimes with the data then available. Changes in the dated breaks, and in this country's status, between builds are listed here. The online probabilities above are never revised.

```{r revisions}
#| echo: false
#| results: asis
revisions_table(rv, with_country = FALSE)
```

```{r close}
#| echo: false
#| include: false
DBI::dbDisconnect(con)
```
