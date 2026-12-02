README
================
Veronica

``` r
library(tidyverse)
library(GGally)
library(corrplot)
library(car)
library(janitor)
```

# 1. Business Understanding

Before looking at the data, we researched which chemical properties winemakers and wine scientists connect to wine quality. Each finding below leads to a hypothesis that we test in Section 4.

**Volatile acidity is a classic wine fault.** Volatile acidity (VA) is mostly acetic acid, the main acid in vinegar. It is produced by spoilage bacteria and, to a lesser extent, by yeast during fermentation (Oklahoma State University Extension, 2025). People start to smell it at roughly 0.6–0.7 g/L, and around 0.9–1.0 g/L many tasters reject the wine (AWRI; Oklahoma State University Extension, 2025). The U.S. legal limit is about 1.2 g/L for red table wine and 1.1 g/L for white (UC Davis Waterhouse Lab). → *Hypothesis 1: Higher volatile acidity is associated with lower quality. The effect may be stronger in red wine, because red wines in this dataset have much higher VA levels, often near or above the sensory threshold.*

**Sulfur dioxide protects wine, but only part of it is active.** SO₂ is added to protect wine against oxidation and microbial spoilage. Only *free* SO₂ provides this protection, and free SO₂ slowly becomes *bound* SO₂ over time (Oklahoma State University Extension). How much of the free SO₂ is in its most protective (molecular) form depends on pH: for the same amount of free SO₂, a wine at pH 3.5 has about twice as much molecular SO₂ as a wine at pH 3.8 (AWRI, 2017). → *Hypothesis 2: The share of SO₂ that is still free (`free_so2_ratio`) separates high- and low-quality wines better than total SO₂ alone.*

**Alcohol shapes how the wine feels and tastes.** Ethanol and pH directly affect most aspects of mouthfeel, such as body, hotness, and bitterness (Gawel et al., 2018). Alcohol also lowers the wine’s density, so density and alcohol are expected to be strongly (negatively) correlated. → *Hypothesis 3: Higher alcohol content is associated with higher quality. Density may look important only because it reflects alcohol.*

**Limitations of the data.** Quality is the median score of at least three wine experts. It is not consumer preference or price. The dataset also has no information on grape variety, brand, or price (Cortez et al., 2009), so some important drivers of quality cannot be studied here.

### References

- Cortez, P., Cerdeira, A., Almeida, F., Matos, T., & Reis, J. (2009). Modeling wine preferences by data mining from physicochemical properties. *Decision Support Systems, 47*(4), 547–553. <https://doi.org/10.1016/j.dss.2009.05.016>
- Oklahoma State University Extension. (2025). *Volatile acidity in wine* (HLA-6264). <https://extension.okstate.edu/fact-sheets/volatile-acidity-in-wine.html>
- Oklahoma State University Extension. *Understanding free sulfur dioxide (FSO₂) in wine* (HLA-6263). <https://extension.okstate.edu/fact-sheets/understanding-free-sulfur-dioxide-fso2-in-wine.html>
- Australian Wine Research Institute (AWRI). *Ask the AWRI: Volatile acidity.* <https://www.awri.com.au/wp-content/uploads/2018/03/s1982.pdf>
- Australian Wine Research Institute (AWRI). (2017). Understanding molecular SO₂. *Grapegrower & Winemaker*, 636. <https://www.awri.com.au/s1886>
- Gawel, R., Smith, P. A., Cicerale, S., & Keast, R. (2018). The mouthfeel of white wine. *Critical Reviews in Food Science and Nutrition, 58*(17), 2939–2956. <https://doi.org/10.1080/10408398.2017.1346584>
- UC Davis Waterhouse Lab. *Volatile acidity.* <https://waterhouse.ucdavis.edu/node/521>

# 2. Data Understanding

The data comes from the [UCI Wine Quality Data Set](https://archive.ics.uci.edu/dataset/186/wine+quality) (Cortez et al., 2009). It contains physicochemical test results for red and white variants of Portuguese *Vinho Verde* wine. The target variable, `quality`, is the median of at least three expert sensory ratings on a 0–10 scale. The data does not include grape type, brand, or price.

``` r
# The files are semicolon-separated, so we use read_delim()
# clean_names() converts names like "fixed acidity" to "fixed_acidity"
red   <- read_delim("winequality-red.csv",   delim = ";") %>% clean_names()
white <- read_delim("winequality-white.csv", delim = ";") %>% clean_names()

dim(red)    # rows (samples) x columns (features)
```

    ## [1] 1599   12

``` r
dim(white)
```

    ## [1] 4898   12

``` r
glimpse(red)
```

    ## Rows: 1,599
    ## Columns: 12
    ## $ fixed_acidity        <dbl> 7.4, 7.8, 7.8, 11.2, 7.4, 7.4, 7.9, 7.3, 7.8, 7.5…
    ## $ volatile_acidity     <dbl> 0.700, 0.880, 0.760, 0.280, 0.700, 0.660, 0.600, …
    ## $ citric_acid          <dbl> 0.00, 0.00, 0.04, 0.56, 0.00, 0.00, 0.06, 0.00, 0…
    ## $ residual_sugar       <dbl> 1.9, 2.6, 2.3, 1.9, 1.9, 1.8, 1.6, 1.2, 2.0, 6.1,…
    ## $ chlorides            <dbl> 0.076, 0.098, 0.092, 0.075, 0.076, 0.075, 0.069, …
    ## $ free_sulfur_dioxide  <dbl> 11, 25, 15, 17, 11, 13, 15, 15, 9, 17, 15, 17, 16…
    ## $ total_sulfur_dioxide <dbl> 34, 67, 54, 60, 34, 40, 59, 21, 18, 102, 65, 102,…
    ## $ density              <dbl> 0.9978, 0.9968, 0.9970, 0.9980, 0.9978, 0.9978, 0…
    ## $ p_h                  <dbl> 3.51, 3.20, 3.26, 3.16, 3.51, 3.51, 3.30, 3.39, 3…
    ## $ sulphates            <dbl> 0.56, 0.68, 0.65, 0.58, 0.56, 0.56, 0.46, 0.47, 0…
    ## $ alcohol              <dbl> 9.4, 9.8, 9.8, 9.8, 9.4, 9.4, 9.4, 10.0, 9.5, 10.…
    ## $ quality              <dbl> 5, 5, 5, 6, 5, 5, 5, 7, 7, 5, 5, 5, 5, 5, 5, 5, 7…

The red wine file has **1,599 samples** and the white wine file has **4,898 samples**. Each file has **12 columns**: 11 physicochemical input features and 1 output variable (`quality`).

### Feature descriptions and types

| Feature | Description | Unit | Data type |
|----|----|----|----|
| fixed_acidity | Non-volatile acids (mostly tartaric) | g/dm³ | Ratio |
| volatile_acidity | Acetic acid; high levels give a vinegar taste | g/dm³ | Ratio |
| citric_acid | Adds “freshness” and flavor | g/dm³ | Ratio |
| residual_sugar | Sugar left after fermentation stops | g/dm³ | Ratio |
| chlorides | Amount of salt (sodium chloride) | g/dm³ | Ratio |
| free_sulfur_dioxide | Free form of SO₂; prevents microbial growth and oxidation | mg/dm³ | Ratio |
| total_sulfur_dioxide | Free + bound SO₂ | mg/dm³ | Ratio |
| density | Density of the wine (depends on alcohol and sugar) | g/cm³ | Ratio |
| pH | Acidity on a 0–14 log scale | – | Interval\* |
| sulphates | Potassium sulphate; additive that contributes to SO₂ levels | g/dm³ | Ratio |
| alcohol | Alcohol content | % vol | Ratio |
| quality | Median expert score (0–10) | score | Ordinal |
| type *(added in Section 3)* | Red or white | – | Nominal |

\*pH is logarithmic, so ratios are not meaningful (pH 3 is not “1.5 times” pH 2). For that reason we treat it as interval rather than ratio.

### Missing values and duplicates

``` r
# Number of missing values in each dataset
sum(is.na(red))
```

    ## [1] 0

``` r
sum(is.na(white))
```

    ## [1] 0

``` r
# Number of rows that are exact copies of another row
sum(duplicated(red))
```

    ## [1] 240

``` r
sum(duplicated(white))
```

    ## [1] 937

There are no missing values. However, there are 240 duplicate rows in the red data and 937 in the white data. We discuss how we handle them in Section 3.

### Summary statistics

``` r
summary(red)
```

    ##  fixed_acidity   volatile_acidity  citric_acid    residual_sugar  
    ##  Min.   : 4.60   Min.   :0.1200   Min.   :0.000   Min.   : 0.900  
    ##  1st Qu.: 7.10   1st Qu.:0.3900   1st Qu.:0.090   1st Qu.: 1.900  
    ##  Median : 7.90   Median :0.5200   Median :0.260   Median : 2.200  
    ##  Mean   : 8.32   Mean   :0.5278   Mean   :0.271   Mean   : 2.539  
    ##  3rd Qu.: 9.20   3rd Qu.:0.6400   3rd Qu.:0.420   3rd Qu.: 2.600  
    ##  Max.   :15.90   Max.   :1.5800   Max.   :1.000   Max.   :15.500  
    ##    chlorides       free_sulfur_dioxide total_sulfur_dioxide    density      
    ##  Min.   :0.01200   Min.   : 1.00       Min.   :  6.00       Min.   :0.9901  
    ##  1st Qu.:0.07000   1st Qu.: 7.00       1st Qu.: 22.00       1st Qu.:0.9956  
    ##  Median :0.07900   Median :14.00       Median : 38.00       Median :0.9968  
    ##  Mean   :0.08747   Mean   :15.87       Mean   : 46.47       Mean   :0.9967  
    ##  3rd Qu.:0.09000   3rd Qu.:21.00       3rd Qu.: 62.00       3rd Qu.:0.9978  
    ##  Max.   :0.61100   Max.   :72.00       Max.   :289.00       Max.   :1.0037  
    ##       p_h          sulphates         alcohol         quality     
    ##  Min.   :2.740   Min.   :0.3300   Min.   : 8.40   Min.   :3.000  
    ##  1st Qu.:3.210   1st Qu.:0.5500   1st Qu.: 9.50   1st Qu.:5.000  
    ##  Median :3.310   Median :0.6200   Median :10.20   Median :6.000  
    ##  Mean   :3.311   Mean   :0.6581   Mean   :10.42   Mean   :5.636  
    ##  3rd Qu.:3.400   3rd Qu.:0.7300   3rd Qu.:11.10   3rd Qu.:6.000  
    ##  Max.   :4.010   Max.   :2.0000   Max.   :14.90   Max.   :8.000

``` r
summary(white)
```

    ##  fixed_acidity    volatile_acidity  citric_acid     residual_sugar  
    ##  Min.   : 3.800   Min.   :0.0800   Min.   :0.0000   Min.   : 0.600  
    ##  1st Qu.: 6.300   1st Qu.:0.2100   1st Qu.:0.2700   1st Qu.: 1.700  
    ##  Median : 6.800   Median :0.2600   Median :0.3200   Median : 5.200  
    ##  Mean   : 6.855   Mean   :0.2782   Mean   :0.3342   Mean   : 6.391  
    ##  3rd Qu.: 7.300   3rd Qu.:0.3200   3rd Qu.:0.3900   3rd Qu.: 9.900  
    ##  Max.   :14.200   Max.   :1.1000   Max.   :1.6600   Max.   :65.800  
    ##    chlorides       free_sulfur_dioxide total_sulfur_dioxide    density      
    ##  Min.   :0.00900   Min.   :  2.00      Min.   :  9.0        Min.   :0.9871  
    ##  1st Qu.:0.03600   1st Qu.: 23.00      1st Qu.:108.0        1st Qu.:0.9917  
    ##  Median :0.04300   Median : 34.00      Median :134.0        Median :0.9937  
    ##  Mean   :0.04577   Mean   : 35.31      Mean   :138.4        Mean   :0.9940  
    ##  3rd Qu.:0.05000   3rd Qu.: 46.00      3rd Qu.:167.0        3rd Qu.:0.9961  
    ##  Max.   :0.34600   Max.   :289.00      Max.   :440.0        Max.   :1.0390  
    ##       p_h          sulphates         alcohol         quality     
    ##  Min.   :2.720   Min.   :0.2200   Min.   : 8.00   Min.   :3.000  
    ##  1st Qu.:3.090   1st Qu.:0.4100   1st Qu.: 9.50   1st Qu.:5.000  
    ##  Median :3.180   Median :0.4700   Median :10.40   Median :6.000  
    ##  Mean   :3.188   Mean   :0.4898   Mean   :10.51   Mean   :5.878  
    ##  3rd Qu.:3.280   3rd Qu.:0.5500   3rd Qu.:11.40   3rd Qu.:6.000  
    ##  Max.   :3.820   Max.   :1.0800   Max.   :14.20   Max.   :9.000

### Distribution of the target variable

``` r
table(red$quality)
```

    ## 
    ##   3   4   5   6   7   8 
    ##  10  53 681 638 199  18

``` r
table(white$quality)
```

    ## 
    ##    3    4    5    6    7    8    9 
    ##   20  163 1457 2198  880  175    5

The quality scores observed range only from 3 to 9, even though the scale is 0–10. Most wines are rated 5 or 6, so the classes are **highly imbalanced**: there are very few very poor or excellent wines.

# 3. Data Preparation

We made the following changes to the raw data:

1.  **Cleaned the column names** with `clean_names()` so they have no spaces (done in Section 2).
2.  **Combined the red and white datasets** into one data frame and added a `type` variable. This lets us compare how each factor behaves in red versus white wine.
3.  **Created `quality_group`**: Low (3–4), Medium (5–6), High (7–9). Scores 3 and 9 each have very few samples, so grouping gives each group enough samples for statistical tests.
4.  **Created `free_so2_ratio`** = free SO₂ / total SO₂. This measures what share of the SO₂ is in its active, protective form. We use it as a new feature in Section 4.
5.  **Kept duplicate rows.** The dataset has no wine IDs, so we cannot tell whether duplicates are data-entry errors or different wines that happen to have the same measurements.

``` r
wine <- bind_rows(
  red   %>% mutate(type = "red"),
  white %>% mutate(type = "white")
) %>%
  mutate(
    type = factor(type),
    # (0,4] = Low, (4,6] = Medium, (6,10] = High
    quality_group = cut(quality,
                        breaks = c(0, 4, 6, 10),
                        labels = c("Low", "Medium", "High"),
                        ordered_result = TRUE),
    free_so2_ratio = free_sulfur_dioxide / total_sulfur_dioxide
  )

glimpse(wine)
```

    ## Rows: 6,497
    ## Columns: 15
    ## $ fixed_acidity        <dbl> 7.4, 7.8, 7.8, 11.2, 7.4, 7.4, 7.9, 7.3, 7.8, 7.5…
    ## $ volatile_acidity     <dbl> 0.700, 0.880, 0.760, 0.280, 0.700, 0.660, 0.600, …
    ## $ citric_acid          <dbl> 0.00, 0.00, 0.04, 0.56, 0.00, 0.00, 0.06, 0.00, 0…
    ## $ residual_sugar       <dbl> 1.9, 2.6, 2.3, 1.9, 1.9, 1.8, 1.6, 1.2, 2.0, 6.1,…
    ## $ chlorides            <dbl> 0.076, 0.098, 0.092, 0.075, 0.076, 0.075, 0.069, …
    ## $ free_sulfur_dioxide  <dbl> 11, 25, 15, 17, 11, 13, 15, 15, 9, 17, 15, 17, 16…
    ## $ total_sulfur_dioxide <dbl> 34, 67, 54, 60, 34, 40, 59, 21, 18, 102, 65, 102,…
    ## $ density              <dbl> 0.9978, 0.9968, 0.9970, 0.9980, 0.9978, 0.9978, 0…
    ## $ p_h                  <dbl> 3.51, 3.20, 3.26, 3.16, 3.51, 3.51, 3.30, 3.39, 3…
    ## $ sulphates            <dbl> 0.56, 0.68, 0.65, 0.58, 0.56, 0.56, 0.46, 0.47, 0…
    ## $ alcohol              <dbl> 9.4, 9.8, 9.8, 9.8, 9.4, 9.4, 9.4, 10.0, 9.5, 10.…
    ## $ quality              <dbl> 5, 5, 5, 6, 5, 5, 5, 7, 7, 5, 5, 5, 5, 5, 5, 5, 7…
    ## $ type                 <fct> red, red, red, red, red, red, red, red, red, red,…
    ## $ quality_group        <ord> Medium, Medium, Medium, Medium, Medium, Medium, M…
    ## $ free_so2_ratio       <dbl> 0.3235294, 0.3731343, 0.2777778, 0.2833333, 0.323…

``` r
# Number of wines in each quality group, by type
wine %>%
  tabyl(quality_group, type) %>%
  adorn_totals(c("row", "col")) %>%
  knitr::kable()
```

| quality_group |  red | white | Total |
|:--------------|-----:|------:|------:|
| Low           |   63 |   183 |   246 |
| Medium        | 1319 |  3655 |  4974 |
| High          |  217 |  1060 |  1277 |
| Total         | 1599 |  4898 |  6497 |

# 4. Modeling + Evaluating (EDA & Hypothesis Testing)

In this section, we first explore the data visually to see which features seem related to quality. Then we test the three hypotheses from Section 1 and check the assumptions of every statistical test we use.

``` r
# Fixed colors used in all plots, so the same wine type always has the same color
type_colors    <- c(red = "#f47230", white = "#257de0")
# Quality groups are ordered, so we use one hue from light (Low) to dark (High)
quality_colors <- c(Low = "#9dc8f7", Medium = "#519ced", High = "#1b64be")
```

## 4.1 How is quality distributed?

**Question:** Are red and white wines rated differently?

``` r
wine %>%
  count(type, quality) %>%
  group_by(type) %>%
  mutate(share = n / sum(n)) %>%   # share of wines within each type
  ggplot(aes(x = factor(quality), y = share, fill = type)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  scale_fill_manual(values = type_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Distribution of quality scores by wine type",
       x = "Quality score", y = "Share of wines", fill = "Wine type") +
  theme_minimal()
```

![](README_files/figure-gfm/quality-distribution-1.png)<!-- -->

Both types are dominated by scores of 5 and 6. White wines are rated slightly higher on average (5.88 vs. 5.64). Because the two types have very different chemistry (see the summary statistics in Section 2), we analyze them **separately** in most of the steps below instead of mixing them.

## 4.2 Which features are related to quality?

**Question:** Which chemical features move together with quality, and is this the same for red and white wine?

We use **Spearman’s rank correlation** instead of Pearson’s correlation because `quality` is ordinal. Spearman only assumes the relationship is monotonic (always going up or always going down), not linear.

``` r
features <- c("fixed_acidity", "volatile_acidity", "citric_acid", "residual_sugar",
              "chlorides", "free_sulfur_dioxide", "total_sulfur_dioxide",
              "free_so2_ratio", "density", "p_h", "sulphates", "alcohol")

# Spearman correlation of each feature with quality, computed separately per type
cor_by_type <- wine %>%
  pivot_longer(all_of(features), names_to = "feature", values_to = "value") %>%
  group_by(type, feature) %>%
  summarise(rho = cor(value, quality, method = "spearman"), .groups = "drop")

ggplot(cor_by_type, aes(x = rho, y = reorder(feature, rho), color = type)) +
  geom_vline(xintercept = 0, color = "grey60") +
  geom_point(size = 3) +
  scale_color_manual(values = type_colors) +
  labs(title = "Spearman correlation between each feature and quality",
       x = "Spearman's rho", y = NULL, color = "Wine type") +
  theme_minimal()
```

![](README_files/figure-gfm/correlation-with-quality-1.png)<!-- -->

``` r
# The same numbers as a table
cor_by_type %>%
  pivot_wider(names_from = type, values_from = rho) %>%
  arrange(desc(abs(red))) %>%
  knitr::kable(digits = 2)
```

| feature              |   red | white |
|:---------------------|------:|------:|
| alcohol              |  0.48 |  0.44 |
| volatile_acidity     | -0.38 | -0.20 |
| sulphates            |  0.38 |  0.03 |
| free_so2_ratio       |  0.23 |  0.20 |
| citric_acid          |  0.21 |  0.02 |
| total_sulfur_dioxide | -0.20 | -0.20 |
| chlorides            | -0.19 | -0.31 |
| density              | -0.18 | -0.35 |
| fixed_acidity        |  0.11 | -0.08 |
| free_sulfur_dioxide  | -0.06 |  0.02 |
| p_h                  | -0.04 |  0.11 |
| residual_sugar       |  0.03 | -0.08 |

What stands out:

- **Alcohol** has the strongest positive correlation with quality in both types (about 0.48 in red, 0.44 in white).
- Some features matter for **one type only**. **Sulphates** (0.38) and **citric acid** (0.21) are related to quality in red wine but are close to zero in white wine. **Chlorides** and **density** are more strongly (negatively) related in white wine.
- **Volatile acidity** is negative in both, but about twice as strong in red (−0.38) as in white (−0.20).
- **Free SO₂** has almost no correlation with quality (close to 0). This does **not** necessarily mean it is unimportant: Spearman only detects monotonic relationships, so it can miss a “sweet spot” pattern (see 4.5).

### Correlation among the features (multicollinearity)

``` r
# Spearman correlation between all pairs of features (both types combined)
wine %>%
  select(all_of(features)) %>%
  cor(method = "spearman") %>%
  corrplot(method = "color", type = "upper", tl.col = "black", tl.cex = 0.8,
           addCoef.col = "black", number.cex = 0.55, diag = FALSE)
```

![](README_files/figure-gfm/feature-correlations-1.png)<!-- -->

Several features are strongly related to each other, for example **density and alcohol** (−0.70) and **free and total SO₂** (0.74). Because this plot combines both types, some correlations also reflect the chemical differences between red and white wine. So a feature can look important only because it moves together with another one. We check this for density in 4.6.

## 4.3 Choosing the right statistical tests (checking assumptions)

Most of our tests compare a feature across the three quality groups (Low, Medium, High). The classic test for this is the **one-way ANOVA**, which assumes:

1.  The observations are independent.
2.  The feature is **normally distributed** within each group.
3.  The groups have **equal variances**.

We check assumptions 2 and 3 for the two features we focus on most, alcohol and volatile acidity.

``` r
# Q-Q plots: if the data were normal, the points would follow the straight line
wine %>%
  pivot_longer(c(alcohol, volatile_acidity), names_to = "feature", values_to = "value") %>%
  ggplot(aes(sample = value)) +
  stat_qq(size = 0.6, alpha = 0.4) +
  stat_qq_line(color = "grey30") +
  facet_wrap(feature ~ type, scales = "free", nrow = 2) +
  labs(title = "Normal Q-Q plots", x = "Theoretical quantiles", y = "Sample quantiles") +
  theme_minimal()
```

![](README_files/figure-gfm/normality-qq-1.png)<!-- -->

``` r
# Shapiro-Wilk test of normality, for each type and quality group
wine %>%
  group_by(type, quality_group) %>%
  summarise(alcohol_p          = shapiro.test(alcohol)$p.value,
            volatile_acidity_p = shapiro.test(volatile_acidity)$p.value,
            .groups = "drop") %>%
  knitr::kable(digits = 4, caption = "Shapiro-Wilk p-values")
```

| type  | quality_group | alcohol_p | volatile_acidity_p |
|:------|:--------------|----------:|-------------------:|
| red   | Low           |    0.0320 |             0.1388 |
| red   | Medium        |    0.0000 |             0.0000 |
| red   | High          |    0.2322 |             0.0000 |
| white | Low           |    0.0005 |             0.0000 |
| white | Medium        |    0.0000 |             0.0000 |
| white | High          |    0.0000 |             0.0000 |

Shapiro-Wilk p-values

``` r
# Levene's test of equal variances across quality groups
for (t in c("red", "white")) {
  d <- filter(wine, type == t)
  cat("\n---", t, "wine ---\n")
  print(leveneTest(alcohol ~ quality_group, data = d))
  print(leveneTest(volatile_acidity ~ quality_group, data = d))
}
```

    ## 
    ## --- red wine ---
    ## Levene's Test for Homogeneity of Variance (center = median)
    ##         Df F value Pr(>F)
    ## group    2  0.7375 0.4785
    ##       1596               
    ## Levene's Test for Homogeneity of Variance (center = median)
    ##         Df F value    Pr(>F)    
    ## group    2  17.087 4.547e-08 ***
    ##       1596                      
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## --- white wine ---
    ## Levene's Test for Homogeneity of Variance (center = median)
    ##         Df F value    Pr(>F)    
    ## group    2  15.306 2.363e-07 ***
    ##       4895                      
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## Levene's Test for Homogeneity of Variance (center = median)
    ##         Df F value    Pr(>F)    
    ## group    2  54.731 < 2.2e-16 ***
    ##       4895                      
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

The Q-Q plots curve away from the line (both features are right-skewed), and almost all Shapiro-Wilk p-values are below 0.05. The data are clearly **not normal**. Levene’s test also shows unequal variances in several cases. (With thousands of samples, Shapiro-Wilk flags even tiny deviations, which is why we also look at the Q-Q plots. Both point to the same conclusion here.)

**Decision:** Because the normality assumption is violated, we use **non-parametric tests**, which do not assume normality:

| Question | Test we use | Instead of |
|----|----|----|
| Does a feature differ across the 3 quality groups? | Kruskal-Wallis test | One-way ANOVA |
| Does a feature differ between 2 groups? | Wilcoxon rank-sum test | Two-sample t-test |
| Is a feature monotonically related to quality? | Spearman correlation test | Pearson correlation |
| Are two categorical variables related? | Chi-square test (Fisher’s exact test if expected counts \< 5) | – |

For every Kruskal-Wallis test we also report an **effect size**, epsilon-squared (ε² = H / (n − 1)), because with this many samples even very small differences become “significant”. As a rough guide, ε² ≈ 0.01 is small, 0.08 is medium, and 0.26 or more is large.

``` r
# Helper: Kruskal-Wallis test of a feature across quality groups, with effect size
kw_test <- function(data, feature) {
  res <- kruskal.test(data[[feature]] ~ data$quality_group)
  tibble(feature     = feature,
         H           = unname(res$statistic),
         p_value     = res$p.value,
         epsilon_sq  = unname(res$statistic) / (nrow(data) - 1))
}
```

## 4.4 Hypothesis 1: Volatile acidity lowers quality, especially in red wine

**H0:** Volatile acidity is the same across quality groups. **H1:** It differs (lower in higher-quality wines).

``` r
ggplot(wine, aes(x = quality_group, y = volatile_acidity, fill = quality_group)) +
  geom_boxplot(outlier.size = 0.6, outlier.alpha = 0.4) +
  # dashed line = approximate sensory threshold found in Section 1
  geom_hline(yintercept = 0.7, linetype = "dashed", color = "grey30") +
  facet_wrap(~ type) +
  scale_fill_manual(values = quality_colors, guide = "none") +
  labs(title = "Volatile acidity by quality group",
       subtitle = "Dashed line: approx. sensory threshold (0.7 g/L)",
       x = "Quality group", y = "Volatile acidity (g/L)") +
  theme_minimal()
```

![](README_files/figure-gfm/h1-boxplot-1.png)<!-- -->

``` r
bind_rows(
  kw_test(filter(wine, type == "red"),   "volatile_acidity") %>% mutate(type = "red"),
  kw_test(filter(wine, type == "white"), "volatile_acidity") %>% mutate(type = "white")
) %>%
  knitr::kable(digits = 4)
```

| feature          |        H | p_value | epsilon_sq | type  |
|:-----------------|---------:|--------:|-----------:|:------|
| volatile_acidity | 168.4392 |       0 |     0.1054 | red   |
| volatile_acidity |  92.2610 |       0 |     0.0188 | white |

Volatile acidity differs significantly across quality groups in both types (p \< 0.001). The effect size is clearly **larger in red wine**, which supports our hypothesis.

To make this more practical for a winemaker, we split the wines at the 0.7 g/L sensory threshold and compare how often they end up in each quality group.

``` r
va_table <- wine %>%
  mutate(va_level = if_else(volatile_acidity > 0.7, "Above 0.7 g/L", "At or below 0.7 g/L"))

va_table %>%
  group_by(type, va_level) %>%
  summarise(n_wines   = n(),
            pct_low   = mean(quality_group == "Low")  * 100,
            pct_high  = mean(quality_group == "High") * 100,
            .groups = "drop") %>%
  knitr::kable(digits = 1)
```

| type  | va_level            | n_wines | pct_low | pct_high |
|:------|:--------------------|--------:|--------:|---------:|
| red   | Above 0.7 g/L       |     223 |    13.0 |      3.1 |
| red   | At or below 0.7 g/L |    1376 |     2.5 |     15.3 |
| white | Above 0.7 g/L       |      18 |    38.9 |      5.6 |
| white | At or below 0.7 g/L |    4880 |     3.6 |     21.7 |

``` r
# Red wine: chi-square test (all expected counts are >= 5)
# Note: janitor also has a chisq.test(), so we call the base R version with stats::
red_tab <- with(filter(va_table, type == "red"), table(va_level, quality_group))
red_chi <- stats::chisq.test(red_tab)
red_chi$expected   # check the assumption: every expected count should be >= 5
```

    ##                      quality_group
    ## va_level                    Low    Medium      High
    ##   Above 0.7 g/L        8.786116  183.9506  30.26329
    ##   At or below 0.7 g/L 54.213884 1135.0494 186.73671

``` r
red_chi
```

    ## 
    ##  Pearson's Chi-squared test
    ## 
    ## data:  red_tab
    ## X-squared = 74.881, df = 2, p-value < 2.2e-16

``` r
# White wine: only 18 wines are above 0.7 g/L, so some expected counts are < 5.
# The chi-square test is not reliable here, so we use Fisher's exact test instead.
white_tab <- with(filter(va_table, type == "white"), table(va_level, quality_group))
stats::chisq.test(white_tab)$expected
```

    ##                      quality_group
    ## va_level                      Low     Medium        High
    ##   Above 0.7 g/L         0.6725194   13.43201    3.895468
    ##   At or below 0.7 g/L 182.3274806 3641.56799 1056.104532

``` r
stats::fisher.test(white_tab)
```

    ## 
    ##  Fisher's Exact Test for Count Data
    ## 
    ## data:  white_tab
    ## p-value = 1.778e-06
    ## alternative hypothesis: two.sided

**Result:** 14% of the red wines (223 wines) are above 0.7 g/L, compared with less than 0.5% of white wines. Among red wines above the threshold, about 13% are rated Low and only 3% High. Among red wines below it, 2.5% are Low and 15% are High. Both tests are significant (p \< 0.001). **Hypothesis 1 is supported:** volatile acidity matters most in red wine, because that is where many wines actually cross the level that people can smell.

## 4.5 Hypothesis 2: The share of free SO₂ matters more than total SO₂

**H0:** `free_so2_ratio` is not more strongly related to quality than `total_sulfur_dioxide`.

``` r
# Spearman correlation tests (exact = FALSE because quality has many ties)
so2_features <- c("free_sulfur_dioxide", "total_sulfur_dioxide", "free_so2_ratio")

map_dfr(c("red", "white"), function(t) {
  d <- filter(wine, type == t)
  map_dfr(so2_features, function(f) {
    res <- cor.test(d[[f]], d$quality, method = "spearman", exact = FALSE)
    tibble(type = t, feature = f, rho = unname(res$estimate), p_value = res$p.value)
  })
}) %>%
  knitr::kable(digits = 4)
```

| type  | feature              |     rho | p_value |
|:------|:---------------------|--------:|--------:|
| red   | free_sulfur_dioxide  | -0.0569 |  0.0229 |
| red   | total_sulfur_dioxide | -0.1967 |  0.0000 |
| red   | free_so2_ratio       |  0.2263 |  0.0000 |
| white | free_sulfur_dioxide  |  0.0237 |  0.0970 |
| white | total_sulfur_dioxide | -0.1967 |  0.0000 |
| white | free_so2_ratio       |  0.1958 |  0.0000 |

In red wine, the free SO₂ ratio is slightly more strongly related to quality than total SO₂ (0.23 vs. −0.20). In white wine, the two are about equally strong (0.20 vs. −0.20). So **Hypothesis 2 is only weakly supported**: the ratio is a useful feature, but it is not clearly better than total SO₂.

However, the near-zero correlation of free SO₂ in white wine made us suspicious (see 4.2). We therefore grouped free SO₂ into ranges and looked at the share of Low- and High-quality wines in each range.

``` r
so2_bins <- wine %>%
  filter(type == "white") %>%
  mutate(free_so2_range = cut(free_sulfur_dioxide,
                              breaks = c(0, 10, 20, 50, Inf),
                              labels = c("< 10", "10-20", "20-50", "> 50")))

so2_bins %>%
  group_by(free_so2_range) %>%
  summarise(n_wines  = n(),
            Low      = mean(quality_group == "Low"),
            High     = mean(quality_group == "High")) %>%
  pivot_longer(c(Low, High), names_to = "quality_group", values_to = "share") %>%
  mutate(quality_group = factor(quality_group, levels = c("Low", "High"))) %>%
  ggplot(aes(x = free_so2_range, y = share, fill = quality_group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  scale_fill_manual(values = quality_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "White wine: share of Low and High quality by free SO2 range",
       x = "Free SO2 (mg/L)", y = "Share of wines in this range", fill = "Quality group") +
  theme_minimal()
```

![](README_files/figure-gfm/h2-free-so2-bins-1.png)<!-- -->

``` r
so2_tab <- table(so2_bins$free_so2_range, so2_bins$quality_group)
so2_chi <- stats::chisq.test(so2_tab)
so2_chi$expected   # assumption check: all expected counts are >= 5
```

    ##        
    ##                Low    Medium      High
    ##   < 10    8.331768  166.4077  48.26051
    ##   10-20  26.639241  532.0570 154.30380
    ##   20-50 115.598612 2308.8138 669.58759
    ##   > 50   32.430380  647.7215 187.84810

``` r
so2_chi
```

    ## 
    ##  Pearson's Chi-squared test
    ## 
    ## data:  so2_tab
    ## X-squared = 420.95, df = 6, p-value < 2.2e-16

**Result:** White wines show a clear **“sweet spot”**. When free SO₂ is below 10 mg/L, about 26% of the wines are rated Low. In the 20–50 mg/L range, the Low share drops to about 2% and the High share is highest. Above 50 mg/L, the High share falls again. The chi-square test confirms that free SO₂ range and quality group are related (p \< 0.001). This pattern is invisible in a simple correlation, because the relationship goes up and then down.

## 4.6 Hypothesis 3: Alcohol drives quality, and density only reflects alcohol

**H0:** Alcohol is the same across quality groups.

``` r
ggplot(wine, aes(x = quality_group, y = alcohol, fill = quality_group)) +
  geom_boxplot(outlier.size = 0.6, outlier.alpha = 0.4) +
  facet_wrap(~ type) +
  scale_fill_manual(values = quality_colors, guide = "none") +
  labs(title = "Alcohol content by quality group",
       x = "Quality group", y = "Alcohol (% vol)") +
  theme_minimal()
```

![](README_files/figure-gfm/h3-alcohol-boxplot-1.png)<!-- -->

``` r
bind_rows(
  kw_test(filter(wine, type == "red"),   "alcohol") %>% mutate(type = "red"),
  kw_test(filter(wine, type == "white"), "alcohol") %>% mutate(type = "white")
) %>%
  knitr::kable(digits = 4)
```

| feature |        H | p_value | epsilon_sq | type  |
|:--------|---------:|--------:|-----------:|:------|
| alcohol | 234.3180 |       0 |     0.1466 | red   |
| alcohol | 635.4677 |       0 |     0.1298 | white |

Alcohol differs strongly across quality groups in both types (p \< 0.001), and the effect sizes are **larger than for volatile acidity** (ε² ≈ 0.15 in red and 0.13 in white). High-quality wines have clearly higher alcohol content.

Next, does density matter on its own, or only because it is linked to alcohol? We remove the part of density that alcohol explains (the residuals of a regression of density on alcohol) and check whether what is left is still related to quality. This is a **partial correlation**.

``` r
ggplot(wine, aes(x = alcohol, y = density, color = type)) +
  geom_point(size = 1, alpha = 0.3) +
  scale_color_manual(values = type_colors) +
  coord_cartesian(ylim = c(0.985, 1.005)) +   # zoom in; hides a few extreme points
  labs(title = "Density vs. alcohol", x = "Alcohol (% vol)", y = "Density (g/cm³)",
       color = "Wine type") +
  theme_minimal()
```

![](README_files/figure-gfm/h3-density-scatter-1.png)<!-- -->

``` r
map_dfr(c("red", "white"), function(t) {
  d <- filter(wine, type == t)
  density_left <- resid(lm(density ~ alcohol, data = d))   # density not explained by alcohol
  raw     <- cor.test(d$density,    d$quality, method = "spearman", exact = FALSE)
  partial <- cor.test(density_left, d$quality, method = "spearman", exact = FALSE)
  tibble(type = t,
         rho_density_raw     = unname(raw$estimate),
         rho_density_partial = unname(partial$estimate),
         p_partial           = partial$p.value)
}) %>%
  knitr::kable(digits = 4)
```

| type  | rho_density_raw | rho_density_partial | p_partial |
|:------|----------------:|--------------------:|----------:|
| red   |         -0.1771 |              0.0683 |    0.0063 |
| white |         -0.3484 |              0.0573 |    0.0001 |

**Result:** Density and alcohol are strongly negatively related, especially in white wine. Once alcohol is accounted for, the correlation between density and quality drops from −0.18 to 0.07 (red) and from −0.35 to 0.06 (white). The partial correlations are still statistically significant because the sample is large, but they are very small and even change sign. **Hypothesis 3 is supported:** density looks important mainly because it reflects alcohol content.

## 4.7 Additional finding: Sulphates have a sweet spot in red wine

In 4.2, sulphates were the second strongest feature for red wine. Because SO₂ showed a sweet spot in white wine, we checked whether sulphates in red wine behave the same way.

``` r
sulphate_bins <- wine %>%
  filter(type == "red") %>%
  mutate(sulphate_range = cut(sulphates,
                              breaks = c(0, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0, Inf),
                              labels = c("< 0.5", "0.5-0.6", "0.6-0.7", "0.7-0.8",
                                         "0.8-0.9", "0.9-1.0", "> 1.0")))

sulphate_bins %>%
  group_by(sulphate_range) %>%
  summarise(n_wines = n(), share_high = mean(quality_group == "High")) %>%
  ggplot(aes(x = sulphate_range, y = share_high)) +
  geom_col(fill = type_colors["red"], width = 0.7) +
  geom_text(aes(label = paste0("n=", n_wines)), vjust = -0.5, size = 3, color = "grey30") +
  scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Red wine: share of High-quality wines by sulphate level",
       x = "Sulphates (g/L)", y = "Share rated High (7+)") +
  theme_minimal()
```

![](README_files/figure-gfm/sulphates-bins-1.png)<!-- -->

``` r
# Compare quality of red wines with sulphates in 0.7-0.9 vs. above 0.9 g/L
sweet_spot <- sulphate_bins %>%
  filter(sulphates > 0.7) %>%
  mutate(level = if_else(sulphates <= 0.9, "0.7-0.9", "above 0.9"))

sweet_spot %>%
  group_by(level) %>%
  summarise(n_wines = n(), median_quality = median(quality), mean_quality = mean(quality)) %>%
  knitr::kable(digits = 2)
```

| level     | n_wines | median_quality | mean_quality |
|:----------|--------:|---------------:|-------------:|
| 0.7-0.9   |     364 |              6 |         6.11 |
| above 0.9 |     102 |              6 |         5.70 |

``` r
# Quality is ordinal and not normal, so we use the Wilcoxon rank-sum test
wilcox.test(quality ~ level, data = sweet_spot, exact = FALSE)
```

    ## 
    ##  Wilcoxon rank sum test with continuity correction
    ## 
    ## data:  quality by level
    ## W = 23809, p-value = 3.294e-06
    ## alternative hypothesis: true location shift is not equal to 0

**Result:** The share of High-quality red wines rises from about 3% (below 0.5 g/L) to about 40% (0.8–0.9 g/L), but then **drops** above 0.9 g/L. Red wines between 0.7 and 0.9 g/L are rated significantly higher than those above 0.9 g/L (Wilcoxon test). More sulphates are therefore not always better.

# 5. Deployment (Key Findings)

For the wine producer, our main findings are:

1.  **Alcohol is the strongest single predictor of quality** for both red and white wine. Wines rated 7 or higher have clearly higher alcohol content. Density only looks important because it reflects alcohol, so it should not be used as a separate quality target.
2.  **Volatile acidity is a red-wine problem.** About 14% of the red wines exceed the 0.7 g/L sensory threshold, and these wines are about five times as likely to be rated Low (13% vs. 2.5%). Keeping VA below roughly 0.7 g/L, for example through hygiene and control of acetic acid bacteria, is a practical target for red wine.
3.  **White wine has a free SO₂ “sweet spot” of about 20–50 mg/L.** Below 10 mg/L, about a quarter of white wines are rated Low. Too much free SO₂ (above 50 mg/L) is also linked to fewer High-quality wines. A simple correlation misses this pattern completely.
4.  **Red wine has a sulphate sweet spot of about 0.7–0.9 g/L.** Moving from low sulphate levels into this range is associated with a much higher share of High-quality wines, but going above 0.9 g/L is not.
5.  **Red and white wines need different quality rules.** Sulphates and citric acid matter for red wine only, while chlorides matter more for white wine. One quality checklist for both types would be misleading.

**Limitations:** This is an observational study, so the results show associations, not causes. For example, a winemaker who adds alcohol will not necessarily get a better wine. The quality scores come from a small number of experts for one region (Vinho Verde), most wines are rated 5 or 6, and we kept duplicate rows that may slightly inflate some counts. The next step would be to test these thresholds in controlled experiments or with a predictive model.
