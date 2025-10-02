Crabs: Bayesian Regression in Stan
================
Ben Smith

- [Exploratory Data Analysis](#exploratory-data-analysis)

``` r
library(dplyr); library(ggplot2); library(rstan)
rstan_options(auto_write = TRUE)
options(mc.cores = parallel::detectCores())
set.seed(20981)
```

``` r
library(tidyverse)
library(rstan)
library(shinystan)
library(bayesplot)
library(MASS)
library(ggplot2)
```

\##Introduction

The following analysis will be performed on a data set in the MASS
package containing the morpholigical measurements of Leptograpus Crabs
(crabs package). The data frame consists of 200 rows and 8 columns
measuring 5 morpholigical features in both sexes of crabs collected in
Australia. Variables include sex, frontal lobe size, rear width,
carapace length, carapace width, and body depth. I chose to explore how
the size of certain morphological features are correlated with other
morphological features. I explored the fit of a linear regression model
to see if the change in one feature can explain the change in another
feature. The exploratory data analysis section below shows the process
of how I decided to choose which variables to proceed with.

## Exploratory Data Analysis

Table 1 shows that the Morphological Measurements of Leptograpsus Crabs
consists of 8 columns: species (SP), sex, index, frontal lobe size (FL),
rear width (RW), carapace length (CL), carapace width (CW), and body
depth (BD). All measurements were made in millimeters and each entry
(row) corresponds to a singular crab.

``` r
library(knitr)
kable(head(crabs), caption = "Table 1: Data Structure for Crabs Dataset")
```

| sp  | sex | index |   FL |  RW |   CL |   CW |  BD |
|:----|:----|------:|-----:|----:|-----:|-----:|----:|
| B   | M   |     1 |  8.1 | 6.7 | 16.1 | 19.0 | 7.0 |
| B   | M   |     2 |  8.8 | 7.7 | 18.1 | 20.8 | 7.4 |
| B   | M   |     3 |  9.2 | 7.8 | 19.0 | 22.4 | 7.7 |
| B   | M   |     4 |  9.6 | 7.9 | 20.1 | 23.1 | 8.2 |
| B   | M   |     5 |  9.8 | 8.0 | 20.3 | 23.0 | 8.2 |
| B   | M   |     6 | 10.8 | 9.0 | 23.0 | 26.5 | 9.8 |

Table 1: Data Structure for Crabs Dataset

Table 2 is checking the last six rows of the data set to check for
easily identifiable inconsistencies in the data such as entry errors or
unexpected values. Additionally we can check for any organizational
structure, extreme values, obvious patterns.

``` r
kable(tail(crabs), caption =  "Table 2: Last six rows of Crabs Dataset")
```

|     | sp  | sex | index |   FL |   RW |   CL |   CW |   BD |
|:----|:----|:----|------:|-----:|-----:|-----:|-----:|-----:|
| 195 | O   | F   |    45 | 21.3 | 18.4 | 43.8 | 48.4 | 20.0 |
| 196 | O   | F   |    46 | 21.4 | 18.0 | 41.2 | 46.2 | 18.7 |
| 197 | O   | F   |    47 | 21.7 | 17.1 | 41.7 | 47.2 | 19.6 |
| 198 | O   | F   |    48 | 21.9 | 17.2 | 42.6 | 47.4 | 19.5 |
| 199 | O   | F   |    49 | 22.5 | 17.2 | 43.0 | 48.7 | 19.8 |
| 200 | O   | F   |    50 | 23.1 | 20.2 | 46.2 | 52.5 | 21.1 |

Table 2: Last six rows of Crabs Dataset

We can see that the last 6 rows are reflective of the first 6 rows which
is good indicator that our data was organized and entered cleanly. For
example we don’t see that certain categories just randomly end by the
end of the data set or organizational scheme doesn’t shift mid data. We
also don’t see and N/As or obviously incorrect values in a dataset that
appears to be ordered from small to large (frontal lobe starts at 8.1
and ascends throughout the index to 23.1).

``` r
#species and sex count
cat_summary <- crabs %>%
  count(sp, sex) %>%
  group_by(sp) %>%
  mutate(percent = n / sum(n) * 1) %>%
  ungroup()
num_vars <- c("FL","RW", "CL", "CW", "BD" )
num_summary <- crabs %>%
  summarise(across(all_of(num_vars), list(mean = mean, sd = sd, min = min, max = max), .names = "{.col}_{.fn}")) %>%
  pivot_longer(everything(), names_to = c("Variable", "Stat"), names_sep = "_", values_to = "Value") %>%
  mutate(Variable = factor(Variable, levels = num_vars), Value = round(Value, 2)) %>%
  pivot_wider(names_from = Stat, values_from = Value) %>%
  arrange(Variable)
  
kable(num_summary, caption = "Table 3 Summary Statistics for numerical variables")
```

| Variable |  mean |   sd |  min |  max |
|:---------|------:|-----:|-----:|-----:|
| FL       | 15.58 | 3.50 |  7.2 | 23.1 |
| RW       | 12.74 | 2.57 |  6.5 | 20.2 |
| CL       | 32.11 | 7.12 | 14.7 | 47.6 |
| CW       | 36.41 | 7.87 | 17.1 | 54.6 |
| BD       | 14.03 | 3.42 |  6.1 | 21.6 |

Table 3 Summary Statistics for numerical variables

``` r
kable(cat_summary, caption = "Table 4: Distribution of Crabs by Species and Sex")
```

| sp  | sex |   n | percent |
|:----|:----|----:|--------:|
| B   | F   |  50 |     0.5 |
| B   | M   |  50 |     0.5 |
| O   | F   |  50 |     0.5 |
| O   | M   |  50 |     0.5 |

Table 4: Distribution of Crabs by Species and Sex

Tables 3 and 4 above give a brief summary of the numerical and
categorical variables. It is important to note that our sample
population of crabs is equivalent between categories, meaning there are
the same number of male and female crabs as well as the same amount of
blue and orange crabs. Numerically, we can see that in the carpace
length and the carapace width we have much higher standard deviation as
compared to the rest of the variables suggesting greater diversity in
this morphological variable. CL and CW have the largest spread from min
to max and the largest means, this is expected as these measurements
being the primary indicators of overall body size. While CL and CW are
the dominant variables in size variation, FL, RW and BD may capture some
finer grain morphology differenes. The span of FL (7.2-23.1mm) could
indicate substantial differences in head shape across the sample.

``` r
ggplot(crabs, aes(x = sp, y = BD, fill = sp)) + geom_boxplot(position = position_dodge(0.8), alpha = 0.7) + labs(title = "Figure 1: Body Depth Against Color in Leptograpsus Variegatus", x = "Species", y = "Body Depth") + scale_fill_manual(values = c("B" = "Steelblue", "O" = "Orange")) + 
  theme(
    plot.title = element_text(hjust = .5, face = "bold", size = 12),
    axis.title = element_text(face = "bold"),
    legend.position = "right"
  )
```

![](figs/unnamed-chunk-6-1.png)<!-- -->

``` r
ggplot(crabs, aes(x = sex, y = BD, fill = sp)) + geom_boxplot(position = position_dodge(0.8), alpha = 0.7) + labs(title = "Figure 2: Body Depth Against Sex in Leptograpsus Variegatus", x = "Sex", y = "Body Depth") + scale_fill_manual(values = c("B" = "Steelblue", "O" = "Orange")) + 
  theme(
    plot.title = element_text(hjust = .75, face = "bold", size = 12),
    axis.title = element_text(face = "bold"),
    legend.position = "right"
  )
```

![](figs/unnamed-chunk-7-1.png)<!-- --> Figure 1 and 2 show us that
there is indeed a difference in body depth between species but
interestingly enough the difference in body depth between sex is much
more subtle as compared to the difference bewteen species.

``` r
ggplot(data = crabs, aes(BD, RW, color = sp)) + geom_point(alpha = 0.7, size = 2) + scale_color_manual(values = c('blue', 'orange')) + labs(title = "Fig. 3 Body Depth vs Rear Width", x= "Body Depth (mm)", y = "Rear Width (mm)") +  theme(plot.title = element_text(hjust = 0.5, face = "bold"),axis.title = element_text(face = "bold"), panel.grid.minor = element_blank())
```

![](figs/unnamed-chunk-8-1.png)<!-- --> The scatter plot above suggests
that Body Depth and Rear width can be explained linearly. Adding species
into the plot by color reveals the slight difference we identified in
the boxplot. At lower values of BD and RW the blue species seems to be
slightly greater than the orange species however, it is possible that
there is just simply is a lack of data for smaller crabs in the orange
species, and as the trend continues the difference seems to lessen
slightly. Towards the higher end of BD and RW we see that we have more
points for the orange species while in the middle the difference is
somewhat homogenous for both species with blue perhaps slightly higher
in the middle of the data. The lack of data for blue crabs in the higher
range (roughly 18 and greater) may indicate that the orange species is
just naturally larger and and the blue species is naturally a bit
smaller (there are more data points for the blue in the low range) or it
could be that in collecting the crabs the researchers failed to get
enough large blue crabs and enough small orange crabs. Despite slight
heteroskedasticity, it looks as if this could be described by a linear
model.

\##Data Manipulation and Choosing Priors The data will require some
slight manipulation, mainly the data should be mean centered. Without
centering the intercept instead of corresponding to the expected rear
width for a crab with average body depth it would instead represent the
expected rear width when body depth = 0, which does not make sense
biologically. Put more concisely, the zero point does not have a
meaningful interpretation in this context.

``` r
BD_mc <- crabs$BD - mean(crabs$BD)
Nc <- NROW(crabs)
xc <- BD_mc
yc <- crabs$RW
stan_data_crabs <- list(N = Nc, x = xc, y = yc)
```

``` r
##optimizing STAN
rstan_options(auto_write = TRUE)
options(mc.cores = parallel::detectCores())
```

``` stan
data {
  int<lower=1> N;
  vector[N] x;                   // centered BD (mm)
  vector<lower=0>[N] y;          // RW (mm)
}
parameters {
  real alpha;                    // intercept: RW at avg BD
  real beta;                     // slope: ΔRW per 1 mm BD
  real<lower=0> sigma;           // residual SD (mm)
}
model {
  // Weakly-informative, scale-aware priors
  alpha ~ normal(mean(y), 5 * sd(y));   // near mean RW, very wide
  beta  ~ normal(0, 2);                  // loosen to 5 if you want
  sigma ~ cauchy(0, 2.5);                // or: sigma ~ exponential(1 / sd(y))

  // Likelihood
  y ~ normal(alpha + beta * x, sigma);
}
generated quantities {
  vector[N] mu = alpha + beta * x;
  vector[N] y_rep;
  for (n in 1:N) y_rep[n] = normal_rng(mu[n], sigma);
}
```

``` r
set.seed(20981)
BD_RW <- sampling(WtHt, data = stan_data_crabs, refresh = 0)
```

\##Diagnosing The Model

``` r
library(bayesplot)
posterior <- rstan::extract(BD_RW, pars = c("alpha", "beta", "sigma"), permuted = FALSE)
bayesplot::mcmc_acf(posterior, pars = c("alpha","beta","sigma")) + labs(title = "Fig. 4 MCMC Autocorrelation Plot")
```

![](figs/unnamed-chunk-13-1.png)<!-- -->

``` r
bayesplot::mcmc_trace(posterior, pars = c("alpha", "beta", "sigma")) + labs(title = "Fig 5: MCMC Trace Plot")
```

![](figs/unnamed-chunk-14-1.png)<!-- -->

The autocorrelation plot (fig. 4) drops off quickly and does not show a
worrying amount of correlation with delay within the parameters. The
trace plot (fig. 5) looks homogenous for all parameters indicating a
good model.

\##Summarizing The Model

``` r
#print(BD_RW, pars = c("alpha", "beta", "sigma"))
sum_tbl <- as.data.frame(summary(BD_RW, pars = c("alpha","beta","sigma"))$summary)
kable(round(sum_tbl[, c("mean","sd","2.5%","50%","97.5%")], 3),
      caption = "Table 5: Posterior summaries for α, β, σ")
```

|       |   mean |    sd |   2.5% |    50% |  97.5% |
|:------|-------:|------:|-------:|-------:|-------:|
| alpha | 12.738 | 0.088 | 12.567 | 12.737 | 12.906 |
| beta  |  0.668 | 0.025 |  0.619 |  0.668 |  0.716 |
| sigma |  1.187 | 0.060 |  1.078 |  1.185 |  1.312 |

Table 5: Posterior summaries for α, β, σ

Table 5 summarizes the model statistics and the narrow 95% credible
intervals indicates a strong positive relationship between body depth
and rear width in the crab data. Alpha’s interval of 12.57 to 12.91 and
betas interval of 0.62 to 0.72 are both quite narrow lending credibility
that the model has a high degree of precision. There is a moderate
degree of variablity around the regression line (sigma = 1.19). R_hat =
1.00 for every parameter confirming that model chains converged
successfully and sample sizes were sufficiently large (\<3700) enough
for reliable estimation.

\##Visualizing the Model

``` r
posterior <- as.array(BD_RW)
bayesplot::mcmc_pairs(posterior, pars = c("alpha", "beta", "sigma"), off_diag_args = list(size = 1, alpha = 0.5))
```

<figure>
<img src="figs/fig-mcmc-pairs-1.png"
alt="Fig. 6 MCMC pairs plot α, β, and σ" />
<figcaption aria-hidden="true">Fig. 6 MCMC pairs plot α, β, and
σ</figcaption>
</figure>

``` r
bayesplot::mcmc_dens(posterior, pars = c("alpha", "beta", "sigma"))
```

<figure>
<img src="figs/fig-mcmc-dens-1.png"
alt="Fig. 6 MCMC Density plot α, β, and σ" />
<figcaption aria-hidden="true">Fig. 6 MCMC Density plot α, β, and
σ</figcaption>
</figure>

``` r
plot(BD_RW, pars = c("alpha", "beta", "sigma"))
```

![](figs/unnamed-chunk-16-1.png)<!-- -->
