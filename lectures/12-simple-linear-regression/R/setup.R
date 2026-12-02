# Student-facing data and reusable computations. Run from the project root.
library(ggplot2)
library(dplyr)
col_line <- '#00658b'
col_cef <- '#b54730'
col_alt <- '#887332'
col_point <- '#687785'
theme_set(theme_minimal(base_size = 16) + theme(panel.grid.minor = element_blank(),
  plot.title.position = 'plot', legend.position = 'bottom',
  axis.title = element_text(size=14), axis.text = element_text(size=11),
  plot.subtitle = element_text(size=12), legend.text = element_text(size=12),
  legend.title = element_text(size=12), plot.margin = margin(8,10,8,10)))
elections <- read.csv('data/elections.csv')
election14 <- elections |> filter(year == 2014, !is.na(dv), !is.na(dpres))
districts <- read.csv('data/district-demographics.csv')
stopifnot(all(districts$density > 0), all(districts$foreign_born > 0))
# Hypothetical individual-level fundraising experiment; these are simulated data.
make_campaign <- function(seed = 1202, n0 = 240, n1 = 80) {
  set.seed(seed)
  data.frame(id = seq_len(n0+n1), treatment = rep(c(0,1),c(n0,n1)),
    donation = c(rgamma(n0,shape=4,scale=2), rgamma(n1,shape=1,scale=12)))
}
campaign <- make_campaign()
# Resample independent people WITHIN each arm, retaining the original arm sizes.
bootstrap_difference <- function(data, B = 2000, seed = 1203) {
  stopifnot(all(data$treatment %in% c(0,1)), !anyNA(data$donation))
  y0 <- data$donation[data$treatment == 0]
  y1 <- data$donation[data$treatment == 1]
  stopifnot(length(y0)>1, length(y1)>1)
  set.seed(seed)
  replicate(B, {
    draw0 <- sample(y0,length(y0),replace=TRUE)
    draw1 <- sample(y1,length(y1),replace=TRUE)
    mean(draw1) - mean(draw0)
  })
}
# Known CEF for an explicitly hypothetical polling-place example.
wait_mean <- function(income) 5 + 55 * exp(-income/60)
# Income measured in $1,000s. The density integrates to one on [20,200].
income_density <- function(x, shape1=2, shape2=5) dbeta((x-20)/180,shape1,shape2)/180
projection <- function(shape1=2, shape2=5) {
  expect <- function(f) integrate(function(x) f(x)*income_density(x,shape1,shape2),20,200)$value
  ex <- expect(function(x)x); ey <- expect(wait_mean)
  slope <- (expect(function(x)x*wait_mean(x))-ex*ey)/(expect(function(x)x^2)-ex^2)
  c(intercept=ey-slope*ex, slope=slope)
}
