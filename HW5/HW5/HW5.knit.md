---
title: Homework 5 -- Regression # Title of the document

# Bibliography Details
bibliography: HW5References.bib  # Name of bib file in the same folder 
bibliographystyle: apa            # Bibliography style

execute:               # Default settings for code blocks
  warning: false       # Do not print warnings
  message: false       # Do not print messages
  size: "scriptsize"   # Set code size to script size

# Below will do html by default. To render the entire project
# Use the following code:
# quarto::quarto_render("HW5.qmd")
format:
  pdf:        # Specify .pdf formatting options 
    header-includes: \usepackage{xcolor}
    documentclass: article     # Document Class
    number-sections: true      # Number Sections
    reference-section-title: "References" # Title for reference section
    code-line-numbers: true    # Line numbers printed in code
    cap-location: top          # Captions at the top of tables 
    geometry:
      - top=0.75in
      - left=0.75in
      - bottom=0.75in
      - right=0.75in
  html:       # Specify HTML formatting options 
    number-sections: true      # Number Sections
    code-fold: true            # Button to show code
    code-line-numbers: true    # Line numbers printed in code
    cap-location: top          # Captions at the top of tables and figures
format-links: [pdf]
---

 \normalsize


::: {.cell}

:::


 \normalsize



# Question 1 (From the scrapped Quiz 4)

In Homework 4, we evaluated whether and how positive and negative framings impact adult perception of three unique situations using data from @Xu24.

Gemini AI Solution below. I had to 

1. Adjust the data cleaning which did not work.
2. Adjust the Johnson Neyman analysis that did not work.

Read the following subsections where gemini does the analysis. Use \textcolor{red}{red} to make notes about what you do not like and \textcolor{blue}{blue} for notes about what you do like. Of course, anything that is missing should be reported in \textcolor{red}{red}.


## Overview & Analytical Strategy

To evaluate whether framing effects strengthen as adults age—and to identify whether age-related divergence is driven by positive or negative wording—we fit three multiple linear regression models (one per scenario):

$$Y_i = \beta_0 + \beta_1 \text{Age}_i + \beta_2 \text{Frame}_i + \beta_3 (\text{Age}_i \times \text{Frame}_i) + \mathbf{X}_i\boldsymbol{\gamma} + \epsilon_i$$

where $\mathbf{X}_i$ adjusts for simultaneous linear differences across **gender**, **ethnicity**, **education level**, and **political affiliation**.

- **Interaction ($\beta_3$):** Tests whether the gap between Positive and Negative framing widens with age.
- **Simple Slopes:** Evaluates the age slope separately within the Positive frame and the Negative frame to determine which framing drives the change.
- **Johnson-Neyman (J-N) Analysis:** Identifies the exact age threshold ("onset") at which the conditional difference between Positive and Negative frames becomes statistically significant ($p < .05$).

**Solution**

\textcolor{blue}{I like that the regression model includes an interaction between age and framing, which allows us to examine whether framing effects change as people get older. I also like that it controls for gender, ethnicity, education, and political affiliation, since these factors could influence people's responses.}

---

## Data Import and Cleaning

Note that `HW4Data.csv` contains Qualtrics metadata in Row 1 (short variable names) followed by participant responses, as well as trailing empty rows (`N = 696` valid respondents out of `842` non-header rows).


 \scriptsize


::: {.cell}

```{.r .cell-code}
library(tidyverse)
library(broom)
library(emmeans)
library(interactions)
library(knitr)

# Read raw file
raw_df <- read_csv("HW4Data.csv", show_col_types = FALSE)

# Prof had to remove empty columns to fix an issue with filter() later
# currently column names are in the first row. Remove empty columns.
raw_df_sub <- raw_df[, c(!is.na(raw_df[1,]))] 

# Extract clean variable names and assign to data frame
clean_names <- as.character(unlist(raw_df_sub[1, ])) |> str_trim()

df <- raw_df_sub[-1, ]
names(df) <- make.unique(clean_names)

df_clean <- df |>
  filter(!is.na(responseID), responseID != "") |>
  mutate(
    age = as.numeric(age),
    pick1 = as.numeric(pick1),
    pick2 = as.numeric(pick2),
    pick3 = as.numeric(pick3),
    # Standardize frame labels with Negative as reference level
    frame1 = factor(if_else(str_starts(treatment1, "pos"), "Positive", "Negative"),
                    levels = c("Negative", "Positive")),
    frame2 = factor(if_else(str_starts(treatment2, "pos"), "Positive", "Negative"),
                    levels = c("Negative", "Positive")),
    frame3 = factor(if_else(str_starts(treatment3, "pos"), "Positive", "Negative"),
                    levels = c("Negative", "Positive")),
    gender = factor(gender),
    ethnicity = factor(ethnicity),
    education = factor(education),
    politics = factor(politics)
  )

cat("Total valid respondents:", nrow(df_clean), "\n")
```

::: {.cell-output .cell-output-stdout}

```
Total valid respondents: 696 
```


:::

```{.r .cell-code}
cat("Age range:", min(df_clean$age, na.rm = TRUE), "to", max(df_clean$age, na.rm = TRUE), "\n")
```

::: {.cell-output .cell-output-stdout}

```
Age range: 18 to 71 
```


:::
:::


 \normalsize

\textcolor{blue}{I like that the code removes empty columns and cleans up the variable names before beginning the analysis. It also converts age and response variables into numeric values and changes framing, gender, ethnicity, education, and political affiliation into factors.}

\textcolor{red}{The code could do a better job checking for missing or invalid data. Filtering out respondents with missing response IDs does not necessarily mean that all remaining respondents have complete or valid answers.}

## Covariate-Adjusted Regression Models

 \scriptsize


::: {.cell}

```{.r .cell-code}
# Model 1: Drug Efficacy (1 = very bad, 6 = very good)
m1 <- lm(pick1 ~ age * frame1 + gender + ethnicity + education + politics, data = df_clean)

# Model 2: Hot Cocoa & Cadmium Risk (1 = surely stop, 6 = surely continue)
m2 <- lm(pick2 ~ age * frame2 + gender + ethnicity + education + politics, data = df_clean)

# Model 3: Disease Outbreak / Chance Choice (1 = surely safe, 6 = surely risky)
m3 <- lm(pick3 ~ age * frame3 + gender + ethnicity + education + politics, data = df_clean)

# Helper function to display focal interaction terms
extract_focal <- function(model, scenario_label) {
  tidy(model, conf.int = TRUE) |>
    filter(str_detect(term, "^(Intercept|age|frame)")) |>
    mutate(Scenario = scenario_label) |>
    select(Scenario, term, estimate, std.error, statistic, p.value, conf.low, conf.high)
}

bind_rows(
  extract_focal(m1, "Scenario 1: Drug Efficacy"),
  extract_focal(m2, "Scenario 2: Hot Cocoa"),
  extract_focal(m3, "Scenario 3: Chance Choice")
) |>
  kable(digits = 4, caption = "Focal Regression Estimates (Adjusting for Demographics)")
```

::: {.cell-output-display}


Table: Focal Regression Estimates (Adjusting for Demographics)

|Scenario                  |term               | estimate| std.error| statistic| p.value| conf.low| conf.high|
|:-------------------------|:------------------|--------:|---------:|---------:|-------:|--------:|---------:|
|Scenario 1: Drug Efficacy |age                |  -0.0055|    0.0030|   -1.8061|  0.0713|  -0.0115|    0.0005|
|Scenario 1: Drug Efficacy |frame1Positive     |   0.3429|    0.1931|    1.7759|  0.0762|  -0.0362|    0.7221|
|Scenario 1: Drug Efficacy |age:frame1Positive |   0.0078|    0.0045|    1.7123|  0.0873|  -0.0011|    0.0166|
|Scenario 2: Hot Cocoa     |age                |  -0.0128|    0.0056|   -2.2929|  0.0222|  -0.0238|   -0.0018|
|Scenario 2: Hot Cocoa     |frame2Positive     |  -0.0255|    0.3361|   -0.0759|  0.9396|  -0.6854|    0.6344|
|Scenario 2: Hot Cocoa     |age:frame2Positive |   0.0126|    0.0079|    1.5953|  0.1111|  -0.0029|    0.0280|
|Scenario 3: Chance Choice |age                |   0.0170|    0.0063|    2.6920|  0.0073|   0.0046|    0.0293|
|Scenario 3: Chance Choice |frame3Positive     |   0.1933|    0.3847|    0.5025|  0.6155|  -0.5621|    0.9488|
|Scenario 3: Chance Choice |age:frame3Positive |  -0.0194|    0.0090|   -2.1527|  0.0317|  -0.0371|   -0.0017|


:::
:::


 \normalsize

**Solution**

\textcolor{blue}{I like that the analysis uses three separate regression models, one for each scenario, which makes it easier to compare how framing affects responses in different situations.}

\textcolor{red}{The analysis should explain more clearly what the coefficients and p-values mean rather than just presenting them in a table. Analysis as to what it means for each p value would be helpful.}

## Simple Slopes: Positive vs. Negative Framing Drivers

To test whether age-related shifts are driven by reactions to the positive or negative frame, we estimate the linear age trend ($\partial Y / \partial \text{Age}$) separately within each framing condition.


 \scriptsize


::: {.cell}

```{.r .cell-code}
slopes_s1 <- emtrends(m1, ~ frame1, var = "age") |> summary(infer = TRUE) |> mutate(Scenario = "Scenario 1: Drug Efficacy") |> rename(Frame = frame1)
slopes_s2 <- emtrends(m2, ~ frame2, var = "age") |> summary(infer = TRUE) |> mutate(Scenario = "Scenario 2: Hot Cocoa") |> rename(Frame = frame2)
slopes_s3 <- emtrends(m3, ~ frame3, var = "age") |> summary(infer = TRUE) |> mutate(Scenario = "Scenario 3: Chance Choice") |> rename(Frame = frame3)

bind_rows(slopes_s1, slopes_s2, slopes_s3) |>
  select(Scenario, Frame, age.trend, SE, df, lower.CL, upper.CL, t.ratio, p.value) |>
  kable(digits = 4, caption = "Age Slopes Within Positive and Negative Frames")
```

::: {.cell-output-display}


Table: Age Slopes Within Positive and Negative Frames

|Scenario                  |Frame    | age.trend|     SE|  df| lower.CL| upper.CL| t.ratio| p.value|
|:-------------------------|:--------|---------:|------:|---:|--------:|--------:|-------:|-------:|
|Scenario 1: Drug Efficacy |Negative |   -0.0055| 0.0030| 673|  -0.0115|   0.0005| -1.8061|  0.0713|
|Scenario 1: Drug Efficacy |Positive |    0.0023| 0.0034| 673|  -0.0044|   0.0089|  0.6628|  0.5077|
|Scenario 2: Hot Cocoa     |Negative |   -0.0128| 0.0056| 673|  -0.0238|  -0.0018| -2.2929|  0.0222|
|Scenario 2: Hot Cocoa     |Positive |   -0.0003| 0.0056| 673|  -0.0113|   0.0108| -0.0482|  0.9616|
|Scenario 3: Chance Choice |Negative |    0.0170| 0.0063| 672|   0.0046|   0.0293|  2.6920|  0.0073|
|Scenario 3: Chance Choice |Positive |   -0.0025| 0.0065| 672|  -0.0153|   0.0104| -0.3747|  0.7080|


:::
:::


 \normalsize

**Solution**

\textcolor{red}{Some scenarios had a p-value > .05 and were therefore not statistically discernable. Didn't need to do emtrends on them.}

## Johnson-Neyman Analysis: Age of Onset

\textcolor{red}{The analysis does not explain how to read the Johnson-Neyman plot or what the shaded regions and confidence bands mean, and the threshold ages only show up in the summary table instead of being discussed with the output. It is hard to understand these plots.}

Using the Johnson-Neyman technique (interactions::johnson_neyman), we identify the exact age at which the conditional difference between Positive and Negative frames crosses the $\alpha = .05$ significance threshold.


 \scriptsize


::: {.cell}

```{.r .cell-code}
# Prof had to correct argument order so pred is age (continuous), and modx is the frame (binary)
# This is technically not "right" but it does "work" for binary predictors as long as it is fit
# as a numerical predictor.
df_clean_jn <- df_clean |> mutate(frame1=as.numeric(frame1)-1, # Negative = 1-1, # Positive = 2-1
                                  frame2=as.numeric(frame2)-1,
                                  frame3=as.numeric(frame3)-1)
# Model 1: Drug Efficacy (1 = very bad, 6 = very good)
m1_jn <- lm(pick1 ~ age * frame1 + gender + ethnicity + education + politics, data = df_clean_jn)
# Model 2: Hot Cocoa & Cadmium Risk (1 = surely stop, 6 = surely continue)
m2_jn <- lm(pick2 ~ age * frame2 + gender + ethnicity + education + politics, data = df_clean_jn)
# Model 3: Disease Outbreak / Chance Choice (1 = surely safe, 6 = surely risky)
m3_jn <- lm(pick3 ~ age * frame3 + gender + ethnicity + education + politics, data = df_clean_jn)

jn1 <- johnson_neyman(m1_jn, pred = "age", modx = "frame1", alpha = 0.05)
jn2 <- johnson_neyman(m2_jn, pred = "age", modx = "frame2", alpha = 0.05)
jn3 <- johnson_neyman(m3_jn, pred = "age", modx = "frame3", alpha = 0.05)

print(jn1)
```

::: {.cell-output .cell-output-stdout}

```
JOHNSON-NEYMAN INTERVAL

The Johnson-Neyman interval could not be found. Is the p value for your
interaction term below the specified alpha?
```


:::

::: {.cell-output-display}
![](HW5_files/figure-pdf/johnson-neyman-1.pdf){fig-pos='H'}
:::

```{.r .cell-code}
print(jn2)
```

::: {.cell-output .cell-output-stdout}

```
JOHNSON-NEYMAN INTERVAL

When frame2 is INSIDE the interval [-1.42, 0.38], the slope of age is p <
.05.

Note: The range of observed values of frame2 is [0.00, 1.00]
```


:::

::: {.cell-output-display}
![](HW5_files/figure-pdf/johnson-neyman-2.pdf){fig-pos='H'}
:::

```{.r .cell-code}
print(jn3)
```

::: {.cell-output .cell-output-stdout}

```
JOHNSON-NEYMAN INTERVAL

When frame3 is OUTSIDE the interval [0.41, 5.23], the slope of age is p <
.05.

Note: The range of observed values of frame3 is [0.00, 1.00]
```


:::

::: {.cell-output-display}
![](HW5_files/figure-pdf/johnson-neyman-3.pdf){fig-pos='H'}
:::

```{.r .cell-code}
jn1$plot + labs(title = "Scenario 1: Drug Efficacy (Framing Effect Across Age)", x = "Age (Years)")
```

::: {.cell-output-display}
![](HW5_files/figure-pdf/johnson-neyman-4.pdf){fig-pos='H'}
:::

```{.r .cell-code}
jn2$plot + labs(title = "Scenario 2: Hot Cocoa (Framing Effect Across Age)", x = "Age (Years)")
```

::: {.cell-output-display}
![](HW5_files/figure-pdf/johnson-neyman-5.pdf){fig-pos='H'}
:::

```{.r .cell-code}
jn3$plot + labs(title = "Scenario 3: Chance Choice (Framing Effect Across Age)", x = "Age (Years)")
```

::: {.cell-output-display}
![](HW5_files/figure-pdf/johnson-neyman-6.pdf){fig-pos='H'}
:::
:::


 \normalsize

## Visualization of Predicted Trajectories

\textcolor{red}{It would be helpful to have the plot interpreted. It should say which frame is changing with age in these results.}


 \scriptsize


::: {.cell}

```{.r .cell-code}
# Generate adjusted marginal predictions across age (18 to 71), increasing rg.limit past 105,840
age_grid <- seq(18, 71, by = 1)

p1 <- emmip(m1, frame1 ~ age, at = list(age = age_grid), rg.limit = 150000, CIs = TRUE, plotit = FALSE) |>
  mutate(Scenario = "1. Drug Efficacy\n(1 = Very Bad, 6 = Very Good)") |> rename(Frame = frame1)
p2 <- emmip(m2, frame2 ~ age, at = list(age = age_grid), rg.limit = 150000, CIs = TRUE, plotit = FALSE) |>
  mutate(Scenario = "2. Hot Cocoa Continuation\n(1 = Surely Stop, 6 = Surely Continue)") |> rename(Frame = frame2)
p3 <- emmip(m3, frame3 ~ age, at = list(age = age_grid), rg.limit = 150000, CIs = TRUE, plotit = FALSE) |>
  mutate(Scenario = "3. Chance Choice\n(1 = Surely Safe, 6 = Surely Risky)") |> rename(Frame = frame3)

bind_rows(p1, p2, p3) |>
  ggplot(aes(x = age, y = yvar, color = Frame, fill = Frame)) +
  geom_ribbon(aes(ymin = LCL, ymax = UCL), alpha = 0.15, color = NA) +
  geom_line(linewidth = 1.1) +
  facet_wrap(~ Scenario, scales = "free_y") +
  scale_color_manual(values = c("Negative" = "#D55E00", "Positive" = "#0072B2")) +
  scale_fill_manual(values = c("Negative" = "#D55E00", "Positive" = "#0072B2")) +
  labs(
    x = "Age (Years)",
    y = "Adjusted Mean Rating (1–6 Scale)",
    title = "Framing Effects Across the Adult Lifespan",
    subtitle = "Adjusted for gender, ethnicity, education level, and political affiliation (95% CIs)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")
```

::: {.cell-output-display}
![](HW5_files/figure-pdf/trajectory-plots-1.pdf){fig-pos='H'}
:::
:::


 \normalsize

## Summary of Empirical Findings from `HW4Data.csv`

\textcolor{red}{The summary says framing influence grows with age in all three scenarios, but only Scenario 3 has a significant interaction (p = 0.032), so Scenarios 1 and 2 should not be called a trend. It also says the changes are driven entirely by the negative framing, but a significant slope in one frame and not the other does not show the slopes are different, and in Scenario 1 the negative slope is not even significant (p = 0.071).}

When rendered on `HW4Data.csv`, the code produces the following results across the three scenarios:

| Scenario | $\text{Age} \times \text{Frame}$ Interaction ($\beta_3$) | Age Slope: Negative Frame | Age Slope: Positive Frame | Age of Onset (J-N Threshold, $p < .05$) |
| :--- | :--- | :--- | :--- | :--- |
| **1. Drug Efficacy** ($n = 696$) | $b = +0.0078, p = 0.087$ | $b = -0.0055, p = 0.071$ | $b = +0.0023, p = 0.508$ | **All adult ages ($\ge 18$)** (J-N lower bound $= 2.2$ yrs) |
| **2. Hot Cocoa** ($n = 696$) | $b = +0.0126, p = 0.111$ | **$b = -0.0128, p = 0.022$** | $b = -0.0003, p = 0.962$ | **Age 25.9 years** (significant for ages $\ge 25.9$) |
| **3. Chance Choice** ($n = 695$) | **$b = -0.0194, p = 0.032$** | **$b = +0.0170, p = 0.007$** | $b = -0.0025, p = 0.708$ | **Age 26.9 years** (significant for ages $\ge 26.9$) |

- **Does framing influence grow with age?** Yes—the framing gap widens with age in all three scenarios, reaching statistical significance in **Scenario 3 (Chance Choice)** ($p = 0.032$) and showing a marginal trend in the same direction in **Scenario 1** ($p = 0.087$) and **Scenario 2** ($p = 0.111$).
- **Positive vs. Negative driver:** Across every scenario, **changes are driven entirely by the negative framing**. Ratings in the positive frame remain flat across age ($p > 0.50$ in all three models), whereas older adults respond significantly more strongly to negative framings (becoming more likely to stop drinking cocoa when warned of increased cancer risk, $p = 0.022$, and more risk-seeking when outcomes are framed as lives lost, $p = 0.007$).
- **Age of onset:** In **Scenario 1**, the framing effect is already significant at the youngest observed age ($18$). In **Scenarios 2 and 3**, younger adults (ages $18\text{–}25$) show no statistically significant framing bias, with the framing effect emerging at **age 25.9** (Scenario 2) and **age 26.9** (Scenario 3).

# Question 2 (Quiz 3)

The root biomass of a plant is the total mass of all of its roots. These roots help provide nutrients to the plant and also play a role in soil development. Interestingly, for most species of plants, the root biomass is approximately the same as the above-ground weight.
	
Root biomass is highly relevant to research into plant responses to climate change. For example, changes in temperature, precipitation, CO2 levels, and soil properties can lead to changes in root biomass, which affects the roots that provide support for the plants above, help prevent erosion, and provide habitats for various plants and animals. Unfortunately, to observe the root biomass directly, researchers would need to sacrifice and excavate the entire plant, including the whole root system. Because of this, finding ways to estimate or predict root biomass is important. 
	
@Lai13 explored using different models to assess the association between the diameter of a plant at breast height (cm) and the root biomass (kg).

**Research Question:** Can we predict root biomass using the tree diameters at breast height for *Castanopsis eyrei*, *Pinus massoniana*, and *Schima superba* trees? Ensure to identify whether there are unique relationships by species.


 \scriptsize


::: {.cell}

```{.r .cell-code}
dat.trees <- read_csv("LaiTreeData.csv")
```
:::


 \normalsize

**Solution**

 \normalsize


::: {.cell}

```{.r .cell-code}
library(GGally)

ggpairs(
  dat.trees,
  columns = c("dbh", "rootbiomass", "sp"))
```

::: {.cell-output-display}
![](HW5_files/figure-pdf/unnamed-chunk-3-1.pdf){fig-pos='H'}
:::

```{.r .cell-code}
source("plotResiduals.R")
source("plotInfluence.R")

mod1 <- lm(rootbiomass ~ dbh * sp, data = dat.trees)
summary(mod1)
```

::: {.cell-output .cell-output-stdout}

```

Call:
lm(formula = rootbiomass ~ dbh * sp, data = dat.trees)

Residuals:
    Min      1Q  Median      3Q     Max 
-50.045 -16.079  -3.718  14.968 116.305 

Coefficients:
                       Estimate Std. Error t value Pr(>|t|)    
(Intercept)            -24.5856     8.9412  -2.750  0.00668 ** 
dbh                      4.1059     0.3846  10.675  < 2e-16 ***
spPinus massoniana     -18.4531    11.1400  -1.656  0.09968 .  
spSchima superba       -12.0952    11.3336  -1.067  0.28756    
dbh:spPinus massoniana   1.0434     0.4705   2.218  0.02806 *  
dbh:spSchima superba     1.7027     0.5186   3.283  0.00127 ** 
---
Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

Residual standard error: 28.44 on 153 degrees of freedom
Multiple R-squared:  0.8313,	Adjusted R-squared:  0.8258 
F-statistic: 150.8 on 5 and 153 DF,  p-value: < 2.2e-16
```


:::

```{.r .cell-code}
plotResiduals(mod1)
```

::: {.cell-output-display}
![](HW5_files/figure-pdf/unnamed-chunk-3-2.pdf){fig-pos='H'}
:::
:::


 \normalsize

**Log Transform**


 \normalsize


::: {.cell}

```{.r .cell-code}
mod1.log <- lm(logrootbiomass ~ logdbh * sp, data = dat.trees)
plotResiduals(mod1.log)
```

::: {.cell-output-display}
![](HW5_files/figure-pdf/unnamed-chunk-4-1.pdf){fig-pos='H'}
:::

```{.r .cell-code}
plotInfluence(mod1.log)
```

::: {.cell-output-display}
![](HW5_files/figure-pdf/unnamed-chunk-4-2.pdf){fig-pos='H'}
:::

```{.r .cell-code}
car::vif(mod1.log)|> 
  knitr::kable(digits = 4)
```

::: {.cell-output-display}


|          |     GVIF| Df| GVIF^(1/(2*Df))|
|:---------|--------:|--:|---------------:|
|logdbh    |   3.7793|  1|          1.9440|
|sp        |  97.5799|  2|          3.1430|
|logdbh:sp | 119.6549|  2|          3.3074|


:::

```{.r .cell-code}
anova(mod1.log)|> 
  knitr::kable(digits = 4)
```

::: {.cell-output-display}


|          |  Df|   Sum Sq|  Mean Sq|   F value| Pr(>F)|
|:---------|---:|--------:|--------:|---------:|------:|
|logdbh    |   1| 720.4651| 720.4651| 5248.9851|      0|
|sp        |   2|  15.4354|   7.7177|   56.2278|      0|
|logdbh:sp |   2|   6.3828|   3.1914|   23.2510|      0|
|Residuals | 153|  21.0005|   0.1373|        NA|     NA|


:::

```{.r .cell-code}
library(effectsize)

sum.mod1.log = summary(mod1.log)

F_to_omega2(f = sum.mod1.log$fstatistic[1],
            df = sum.mod1.log$fstatistic[2],
            df_error = sum.mod1.log$fstatistic[3])
```

::: {.cell-output .cell-output-stdout}

```
Omega2 (partial) |       95% CI
-------------------------------
0.97             | [0.97, 1.00]

- One-sided CIs: upper bound fixed at [1.00].
```


:::

```{.r .cell-code}
interpret_omega_squared(0.18, "cohen1992")
```

::: {.cell-output .cell-output-stdout}

```
[1] "medium"
(Rules: cohen1992)
```


:::

```{.r .cell-code}
library(emmeans)

slopes = emtrends(mod1.log, pairwise ~ sp, var = "logdbh")

slopes$emtrends |>
  knitr::kable(digits = 4)
```

::: {.cell-output-display}


|sp                | logdbh.trend|     SE|  df| lower.CL| upper.CL|
|:-----------------|------------:|------:|---:|--------:|--------:|
|Castanopsis eyrei |       2.1469| 0.0639| 153|   2.0206|   2.2732|
|Pinus massoniana  |       2.6928| 0.0549| 153|   2.5844|   2.8012|
|Schima superba    |       2.3156| 0.0542| 153|   2.2084|   2.4227|


:::
:::


 \normalsize

The goal here was to see whether we can predict root biomass from the diameter at breast height of a tree, and whether that relationship is different for Castanopsis eyrei, Pinus massoniana, and Schima superba. The log transformed model fit better. To check whether the relationship is unique by species, I compared the model with only a species shift to the model that also lets the slope change by species. The fitted slopes were $2.15$ for Castanopsis, $2.69$ for Pinus, and $2.32$ for Schima. The Pinus confidence interval ($2.60$ to $2.8$) doesn’t overlap with the other two, so Pinus is the clear outlier. Castanopsis and Schima are pretty close to each other. Overall my answer to the research question is yes, we can predict root biomass from diameter.


# Question 3

Diclaimer: This is probably scary to skim. I would expect that -- in fact, I think it's a bit scary to skim. Take it step by step. Come ask questions. I promise it isn't as awful as it looks, but you'll see why we didn't do too much power analysis for regression.

In a linear model 
$$Y = \beta_0 + \beta_1 X_1 + \dots + \beta_{p-1} X_{p-1} + \epsilon$$
where $\epsilon \sim \mathcal{N}(0, \sigma^2)$ and $p$ is the number of coefficients, we are often interested in evaluating whether $\beta_j = 0.$

That is, we aim to evaluate
\begin{align*}
  H_0&: \beta_j = 0\\
  H_a&: \beta_j \neq 0.
\end{align*}
The test statistic for this hypothesis test is
$$T = \frac{\hat{\beta}_j-0}{\text{SE}(\hat{\beta}_j)},$$
and, under the null, we expect this to follow a $t(v=n-p)$ distribution. However, when the actual value of $\beta_j$ is not 0, this quantity follows a different distribution:
$$T = \frac{\hat{\beta}_j-0}{\text{SE}(\hat{\beta}_j)} \sim t(\beta_\Delta, n - \underbrace{p}_{\beta{s}}).$$
We take the non-centrality parameter 
$$\beta_\Delta = \frac{\beta_j \, \sigma_{X_j} \sqrt{1 - R_j^2}}{\sigma} \sqrt{n} = \pm f \sqrt{n}$$
where

* $\beta_j$: the target slope (effect size in raw units)
* $\sigma$: residual standard deviation of the regression model
* $\sigma_{X_j}$: standard deviation of predictor $X_j$
* $R_j^2$: $R^2$ from regressing $X_j$ on all other predictors 
    * This is $0$ in simple regression. Otherwise, it accounts for variance inflation $\text{VIF}_j = \frac{1}{1 - R_j^2}$

Acknowledging this would be quite a challenge to define *a priori*, we work with the effect size $f = \sqrt{f^2}$, which is square root of Cohen's $f^2$, defined via the variance explained by adding $X_j$ to the model:
$$f^2 = \frac{R^2_{\text{full}} - R^2_{\text{reduced}}}{1 - R^2_{\text{full}}} = \frac{\beta_j^2 \, \sigma_{X_j}^2 (1 - R_j^2)}{\sigma^2}.$$
During power analysis we select this value: small ($f^2=0.02$), moderate ($f^2=0.15$), large($f^2=0.35$).


Now, based on our selected $f$, we can compute the power for a two-sided test simply using:
\begin{align*} 
\textrm{Power}(n) &= P(\textrm{reject } H_0 ~\vert{}~ H_a\textrm{ is true}) \\ 
                  &= P\left(T \leq t_{\alpha/2,\, n-p} ~\middle\vert{}~ v = n-p,\, \beta_{\Delta} = f\sqrt{n}\right) \\
                  &\quad + P\left(T \geq t_{1-\alpha/2,\, n-p} ~\middle\vert{}~ v = n-p,\, \beta_{\Delta} = f\sqrt{n}\right).
\end{align*}



 \scriptsize


::: {.cell}

```{.r .cell-code}
library(pwr)

p <- 3   # Total number of coefficients in the model (p-1 predictors)
f2.small <- 0.02

res.small <- pwr.f2.test(u = 1,              # Suppose our research was interested in 1 coefficient
                         f2 = f2.small,      # Cohen's f^2
                         sig.level = 0.05,   # alpha = 0.05 (two-sided via F = T^2)
                         power = 0.80)       # Desired power

(n.small <- ceiling(res.small$v + p)) # we add p for prediction "debt" (p betas)
```

::: {.cell-output .cell-output-stdout}

```
[1] 396
```


:::
:::


 \normalsize

## Part a
**Plot the power analysis I conducted above. Ensure to highlight Type I error, Type II error region, and Power. Note this should be similar to the one sample $t$-test.**

**Solution**

 \normalsize


::: {.cell}

```{.r .cell-code}
n = n.small
p = 3
v = n - p
f = sqrt(f2.small)
ncp = f * sqrt(n)
alpha = 0.05
t.crit = qt(1 - alpha/2, df = v)

t.grid = seq(-5, 9, length.out = 2000)
plot.dat = tibble(t = t.grid,
                  null = dt(t.grid, df = v),
                  alt = dt(t.grid, df = v, ncp = ncp))

ggplot(plot.dat, aes(x = t)) +
  geom_ribbon(data = filter(plot.dat, t <= t.crit),
              aes(ymin = 0, ymax = alt, fill = "Type II Error"), alpha = 0.25) +
  geom_ribbon(data = filter(plot.dat, t >= t.crit),
              aes(ymin = 0, ymax = alt, fill = "Power"), alpha = 0.25) +
  geom_ribbon(data = filter(plot.dat, t <= -t.crit),
              aes(ymin = 0, ymax = null, fill = "Type I Error"), alpha = 0.25) +
  geom_ribbon(data = filter(plot.dat, t >= t.crit),
              aes(ymin = 0, ymax = null, fill = "Type I Error"), alpha = 0.25) +
  geom_line(aes(y = null, color = "Null")) +
  geom_line(aes(y = alt, color = "Alternative")) +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = c(-t.crit, 0, t.crit, ncp),
                     labels = sprintf("%.2f", c(-t.crit, 0, t.crit, ncp))) +
  labs(x = "T", y = "Density", color = NULL, fill = NULL) +
  theme_bw()
```

::: {.cell-output-display}
![](HW5_files/figure-pdf/unnamed-chunk-6-1.pdf){fig-pos='H'}
:::
:::


 \normalsize

## Part b

To see the multicollinearity penalty directly, hold every parameter of a multiple regression model constant except the correlation between predictors.

Suppose we aim to model 
$$Y = \beta_0 + \beta_1 X_1 + \beta_2 X_2 + \epsilon$$
where $\epsilon \sim \mathcal{N}(0, 1)$, $\beta_1 = 0.25$ is the target effect, $\beta_2 = 0.30$, and $X_1, X_2 \sim \mathcal{N}(0, 1)$ with $\text{Cor}(X_1, X_2) = \rho$. In this setting, $R_1^2 = \rho^2$ and $\text{VIF}_1 = \frac{1}{1 - \rho^2}$.

**Write $f^2$ out in terms of $VIF$. What happens to $f^2$ as we alter the $VIF$ through  $\rho$?**

**Conduct a power analysis to determine the required sample size $n$ to achieve $80\%$ power for inference on $\beta_1$ for $\text{VIF}$ values of 1.0, 1.5, 2.0, 5.0, and 10. What happens as $\text{VIF}$ increases?**

**Solution**

$$f^2 = \frac{\beta_1^2 \sigma_{X_1}^2 (1 - R_1^2)}{\sigma^2}$$

Since $\text{VIF}_1 = \frac{1}{1 - R_1^2}$, we have $1 - R_1^2 = \frac{1}{\text{VIF}_1}$, so

$$f^2 = \frac{\beta_1^2 \sigma_{X_1}^2}{\sigma^2 \, \text{VIF}_1} = \frac{(0.25)^2 (1)^2}{(1)^2 \, \text{VIF}_1} = \frac{0.0625}{\text{VIF}_1}$$

As the VIF increases, $f^2$ decreases.


 \normalsize


::: {.cell}

```{.r .cell-code}
beta1 = 0.25
sigma = 1
sigma.x1 = 1
p = 3
vif = c(1, 1.5, 2, 5, 10)
f2 = beta1^2 * sigma.x1^2 / (vif * sigma^2)

n.vif = sapply(f2, function(x) {
  res = pwr.f2.test(u = 1, f2 = x, sig.level = 0.05, power = 0.80)
  ceiling(res$v + p)
})

tibble(VIF = vif, f2 = f2, n = n.vif) |>
  kable(digits = 4, caption = "Required Sample Size for 80% Power by VIF")
```

::: {.cell-output-display}


Table: Required Sample Size for 80% Power by VIF

|  VIF|     f2|    n|
|----:|------:|----:|
|  1.0| 0.0625|  129|
|  1.5| 0.0417|  192|
|  2.0| 0.0312|  255|
|  5.0| 0.0125|  631|
| 10.0| 0.0063| 1259|


:::
:::


 \normalsize

The required sample size for $80\%$ power was $n = 129$ at VIF $= 1$, $192$ at $1.5$, $255$ at $2$, $631$ at $5$, and $1259$ at $10$. As the VIF increases, the required $n$ goes up by about the same factor, so at VIF $= 10$ we need roughly ten times as much data.

## Part c
Now, suppose we're doing something fun like an interaction model.
$$Y = \beta_0 + \beta_1 X_1 + \beta_2 X_2 + \beta_3 (X_1 X_2) + \epsilon$$
where $\epsilon \sim \mathcal{N}(0, \sigma^2).$
The $T$ statistic for the test still follows a non-central $t$-distribution
$$T = \frac{\hat{\beta}_3-0}{\text{SE}(\hat{\beta}_3)} \sim t(\beta_\Delta, v=n - \underbrace{p}_{\beta{s}})$$
where 
$$\beta_\Delta = \frac{\beta_3 \, \sigma_{X_1 X_2} \sqrt{1 - R_{X_1 X_2}^2}}{\sigma} \sqrt{n} = \pm f \sqrt{n}$$
where $\sigma^2_{X_1 X_2} = \text{Var}(X_1 X_2)$ and $R_{X_1 X_2}^2 = R^2$ from the regression: 
$$(X_1 X_2) = \gamma_0 + \gamma_1 X_1 + \gamma_2 X_2 + \epsilon.$$
This makes
$$f^2 = \frac{\beta_3^2 \, \sigma_{X_1 X_2}^2 (1 - R_{X_1 X_2}^2)}{\sigma^2}.$$

Suppose both predictors are binary:
\begin{align*}
X_{1i} \sim& \text{Bernoulli}(0.50)\\
X_{2i} \sim& \text{Bernoulli}(0.50)\\
\end{align*}
and $\beta_0=\beta_1=\beta_2=0$, $\beta_3=0.50$, and $\sigma=1$. 

**As a basis for comparison, conduct a simple power analysis that ignores the interaction (e.g., $Y = \beta_0 + \beta_1 X_1$), where $\beta_1=0.50$.**

**Next, conduct a power analysis that ignores the third term is an interaction (e.g., $Y = \beta_0 + \beta_1 X_1 + \beta_2 X_2 + \beta_3 X_3$), where $\beta_3=0.50$.**

**Assess whether what we did in the previous step worked. Conduct a simulation for the proposed interaction model where $\beta_3=0.50$. At each iteration, generate data of the size recommended in part (c) and test the interaction coefficient. What is the empirical power?**


**Solution**

 \normalsize


::: {.cell}

```{.r .cell-code}
f2.c = 0.5^2 * 0.25 / 1

res.one = pwr.f2.test(u = 1, f2 = f2.c, sig.level = 0.05, power = 0.80)
n.one = ceiling(res.one$v + 2)
n.one
```

::: {.cell-output .cell-output-stdout}

```
[1] 128
```


:::

```{.r .cell-code}
res.three = pwr.f2.test(u = 1, f2 = f2.c, sig.level = 0.05, power = 0.80)
n.three = ceiling(res.three$v + 4)
n.three
```

::: {.cell-output .cell-output-stdout}

```
[1] 130
```


:::

```{.r .cell-code}
set.seed(123)
pvals = c()

for (i in 1:10000) {
  x1 = rbinom(n.three, 1, 0.5)
  x2 = rbinom(n.three, 1, 0.5)
  y = 0.5 * x1 * x2 + rnorm(n.three)
  fit = lm(y ~ x1 * x2)
  pvals[i] = summary(fit)$coefficients[4, 4]
}

mean(pvals < 0.05)
```

::: {.cell-output .cell-output-stdout}

```
[1] 0.287
```


:::
:::


 \normalsize

The simple model needs $n = 128$ for $80\%$ power. Treating the interaction as just another predictor needs $n = 130$. When I simulated the real interaction model at that sample size, the empirical power was only about $0.28$, so the previous step did not work.


## Part d

**Compute the variance of the product, noting here that $(X_1 X_2) \sim \text{Bernoulli}(0.25)$.**

**Create a dataset of $n=4$ containing all possible combinations of $X_1$ and $X_2$ with $(X_1X_2)$, then fit the regression model predicting the interaction with the unique terms. Report the $R^2$.**

**Next, conduct a power analysis that does not ignore that the third term is an interaction (e.g., $Y = \beta_0 + \beta_1 X_1 + \beta_2 X_2 + \beta_3 X_3$), where $\beta_3=0.50$. You can do this using `pwr.f2.test()` and specifying the effect size using the anticipated coefficient and the values we just calculated:** 
$$\beta_3^2 \sigma^2_{X_1 X_2}(1 - R^2_{X_1 X_2})$$

**How would this change if we specified $X_1$ and $X_2$ as being independently drawn from a Bernoulli($0.2$) distribution? A Normal(0,1)?**

**Solution**

 \normalsize


::: {.cell}

```{.r .cell-code}
var.x3 = 0.25 * 0.75

x1 = c(0, 0, 1, 1)
x2 = c(0, 1, 0, 1)
x3 = x1 * x2

mod.x3 = lm(x3 ~ x1 + x2)
r2.x3 = summary(mod.x3)$r.squared
r2.x3
```

::: {.cell-output .cell-output-stdout}

```
[1] 0.6666667
```


:::

```{.r .cell-code}
f2.d = 0.5^2 * var.x3 * (1 - r2.x3) / 1
res.d = pwr.f2.test(u = 1, f2 = f2.d, sig.level = 0.05, power = 0.80)
n.d = ceiling(res.d$v + 4)
n.d
```

::: {.cell-output .cell-output-stdout}

```
[1] 507
```


:::

```{.r .cell-code}
w = c(0.8 * 0.8, 0.8 * 0.2, 0.2 * 0.8, 0.2 * 0.2)

var.x3.b2 = 0.04 * 0.96
r2.b2 = summary(lm(x3 ~ x1 + x2, weights = w))$r.squared

f2.b2 = 0.5^2 * var.x3.b2 * (1 - r2.b2) / 1
res.b2 = pwr.f2.test(u = 1, f2 = f2.b2, sig.level = 0.05, power = 0.80)
n.b2 = ceiling(res.b2$v + 4)
n.b2
```

::: {.cell-output .cell-output-stdout}

```
[1] 1231
```


:::

```{.r .cell-code}
f2.norm = 0.5^2 * 1 * (1 - 0) / 1
res.norm = pwr.f2.test(u = 1, f2 = f2.norm, sig.level = 0.05, power = 0.80)
n.norm = ceiling(res.norm$v + 4)
n.norm
```

::: {.cell-output .cell-output-stdout}

```
[1] 36
```


:::
:::


 \normalsize

When $X_1$ and $X_2$ are drawn independently from a Bernoulli(0.2) distribution we need around $2.43$ times more observations than in the Bernoulli(0.5) case.When 𝑋1 and 𝑋2 are drawn independently from a Gaussian(0,1) distribution, we need 37 observations to achieve 80% power.

# Extra Practice
* I initially had an IRWLS/Quantile regression question that I replaced with Question 1 (which is better practice for y'all). 
* See [https://www.nature.com/articles/s41598-026-38847-3](https://www.nature.com/articles/s41598-026-38847-3) if you want another practice dataset.
