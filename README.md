Word → R Markdown Practice Document
================

# Instructions

First practice editing the text, **bold text**, numbered lists, tables,
and R code in the Word document. The content below has been converted
into R Markdown so that it can be knitted into an HTML report.

> **Package requirement:** This report requires `knitr`, `ggplot2`,
> `dplyr`, and `tidyr`.\
> If any package is missing, install it in the RStudio Console before
> knitting, for example:\
> `install.packages(c("knitr", "ggplot2", "dplyr", "tidyr"))`

# 1. Research Purpose

This exercise demonstrates how to use R for simple gene-expression data
organization and visualization.

**Main objective:** Compare gene expression between the **Control** and
**Treatment** groups and produce a figure and a summary table.

# 2. Analysis Workflow

1.  Load the required R packages and example data.
2.  Inspect the data columns and missing values.
3.  Calculate the mean expression of each gene in the two groups.
4.  Create a gene-expression bar chart.
5.  Produce a summary table.

# 3. Example Data

The following is a **fictional gene-expression dataset for teaching
purposes**. Each row represents one gene, and each group contains three
samples.

| Gene  | Control_1 | Control_2 | Control_3 | Treat_1 | Treat_2 | Treat_3 |
|:------|----------:|----------:|----------:|--------:|--------:|--------:|
| TP53  |       8.2 |       8.5 |       8.1 |     9.1 |     9.4 |     9.2 |
| BRCA1 |       7.4 |       7.6 |       7.5 |     8.0 |     8.2 |     8.1 |
| MKI67 |       5.1 |       5.3 |       5.2 |     7.2 |     7.5 |     7.4 |
| ESR1  |       9.0 |       8.8 |       9.1 |     6.8 |     6.9 |     6.7 |
| EGFR  |       4.5 |       4.7 |       4.6 |     6.0 |     6.2 |     6.1 |

# 4. R Code and Analysis

## 4.1 Load Packages

The analysis uses **ggplot2** for plotting, **dplyr** for data
manipulation, **tidyr** for reshaping the data, and **knitr** for
formatting the summary table in the HTML report.

``` r
library(knitr)
```

    ## Warning: package 'knitr' was built under R version 4.4.3

``` r
library(ggplot2)
```

    ## Warning: package 'ggplot2' was built under R version 4.4.3

``` r
library(dplyr)
```

    ## Warning: package 'dplyr' was built under R version 4.4.3

``` r
library(tidyr)
```

    ## Warning: package 'tidyr' was built under R version 4.4.3

## 4.2 Create the Example Dataset

The following code reproduces the data shown in the table above.

``` r
expr <- data.frame(
  Gene = c("TP53", "BRCA1", "MKI67", "ESR1", "EGFR"),
  Control_1 = c(8.2, 7.4, 5.1, 9.0, 4.5),
  Control_2 = c(8.5, 7.6, 5.3, 8.8, 4.7),
  Control_3 = c(8.1, 7.5, 5.2, 9.1, 4.6),
  Treat_1 = c(9.1, 8.0, 7.2, 6.8, 6.0),
  Treat_2 = c(9.4, 8.2, 7.5, 6.9, 6.2),
  Treat_3 = c(9.2, 8.1, 7.4, 6.7, 6.1)
)

expr
```

    ##    Gene Control_1 Control_2 Control_3 Treat_1 Treat_2 Treat_3
    ## 1  TP53       8.2       8.5       8.1     9.1     9.4     9.2
    ## 2 BRCA1       7.4       7.6       7.5     8.0     8.2     8.1
    ## 3 MKI67       5.1       5.3       5.2     7.2     7.5     7.4
    ## 4  ESR1       9.0       8.8       9.1     6.8     6.9     6.7
    ## 5  EGFR       4.5       4.7       4.6     6.0     6.2     6.1

## 4.3 Inspect the Data and Missing Values

The original workflow asks students to inspect the data columns and
missing values. The Word document did not include code for this step, so
the following diagnostic code is added without changing the analysis.

``` r
str(expr)
```

    ## 'data.frame':    5 obs. of  7 variables:
    ##  $ Gene     : chr  "TP53" "BRCA1" "MKI67" "ESR1" ...
    ##  $ Control_1: num  8.2 7.4 5.1 9 4.5
    ##  $ Control_2: num  8.5 7.6 5.3 8.8 4.7
    ##  $ Control_3: num  8.1 7.5 5.2 9.1 4.6
    ##  $ Treat_1  : num  9.1 8 7.2 6.8 6
    ##  $ Treat_2  : num  9.4 8.2 7.5 6.9 6.2
    ##  $ Treat_3  : num  9.2 8.1 7.4 6.7 6.1

``` r
colSums(is.na(expr))
```

    ##      Gene Control_1 Control_2 Control_3   Treat_1   Treat_2   Treat_3 
    ##         0         0         0         0         0         0         0

These commands show the structure of the dataset and the number of
missing values in each column.

## 4.4 Reshape the Data and Define Groups

The wide-format dataset is converted to long format. Sample names
beginning with `Control` are assigned to the **Control** group; all
remaining samples are assigned to the **Treatment** group.

``` r
long_data <- expr %>%
  pivot_longer(
    cols = -Gene,
    names_to = "Sample",
    values_to = "Expression"
  ) %>%
  mutate(
    Group = ifelse(grepl("^Control", Sample), "Control", "Treatment")
  )

long_data
```

    ## # A tibble: 30 × 4
    ##    Gene  Sample    Expression Group    
    ##    <chr> <chr>          <dbl> <chr>    
    ##  1 TP53  Control_1        8.2 Control  
    ##  2 TP53  Control_2        8.5 Control  
    ##  3 TP53  Control_3        8.1 Control  
    ##  4 TP53  Treat_1          9.1 Treatment
    ##  5 TP53  Treat_2          9.4 Treatment
    ##  6 TP53  Treat_3          9.2 Treatment
    ##  7 BRCA1 Control_1        7.4 Control  
    ##  8 BRCA1 Control_2        7.6 Control  
    ##  9 BRCA1 Control_3        7.5 Control  
    ## 10 BRCA1 Treat_1          8   Treatment
    ## # ℹ 20 more rows

## 4.5 Calculate Group Means and Standard Deviations

For each gene and experimental group, the mean expression and standard
deviation are calculated.

``` r
summary_data <- long_data %>%
  group_by(Gene, Group) %>%
  summarise(
    Mean_Expression = mean(Expression),
    SD = sd(Expression),
    .groups = "drop"
  )

print(summary_data)
```

    ## # A tibble: 10 × 4
    ##    Gene  Group     Mean_Expression     SD
    ##    <chr> <chr>               <dbl>  <dbl>
    ##  1 BRCA1 Control              7.5  0.1000
    ##  2 BRCA1 Treatment            8.1  0.1000
    ##  3 EGFR  Control              4.6  0.100 
    ##  4 EGFR  Treatment            6.1  0.100 
    ##  5 ESR1  Control              8.97 0.153 
    ##  6 ESR1  Treatment            6.8  0.100 
    ##  7 MKI67 Control              5.2  0.100 
    ##  8 MKI67 Treatment            7.37 0.153 
    ##  9 TP53  Control              8.27 0.208 
    ## 10 TP53  Treatment            9.23 0.153

## 4.6 Summary Table

The same `summary_data` object is formatted with `knitr::kable()` so
that the knitted HTML report contains a readable summary table.

``` r
knitr::kable(
  summary_data,
  digits = 2,
  caption = "Mean Gene Expression and Standard Deviation by Group"
)
```

| Gene  | Group     | Mean_Expression |   SD |
|:------|:----------|----------------:|-----:|
| BRCA1 | Control   |            7.50 | 0.10 |
| BRCA1 | Treatment |            8.10 | 0.10 |
| EGFR  | Control   |            4.60 | 0.10 |
| EGFR  | Treatment |            6.10 | 0.10 |
| ESR1  | Control   |            8.97 | 0.15 |
| ESR1  | Treatment |            6.80 | 0.10 |
| MKI67 | Control   |            5.20 | 0.10 |
| MKI67 | Treatment |            7.37 | 0.15 |
| TP53  | Control   |            8.27 | 0.21 |
| TP53  | Treatment |            9.23 | 0.15 |

Mean Gene Expression and Standard Deviation by Group

## 4.7 Plot Mean Gene Expression

The following plot preserves the logic of the original Word code: mean
expression is shown for each gene, with Control and Treatment bars
displayed side by side.

``` r
ggplot(
  summary_data,
  aes(x = Gene, y = Mean_Expression, fill = Group)
) +
  geom_col(position = "dodge") +
  theme_bw() +
  labs(
    title = "Mean Gene Expression",
    x = "Gene",
    y = "Mean expression"
  )
```

<img src="Word_to_RMarkdown_Practice_files/figure-gfm/gene-expression-plot-1.png" alt="" style="display: block; margin: auto;" />

# 5. Expected Output

If all required packages are installed and the R code runs successfully,
the knitted report should contain:

- A bar chart comparing the mean expression of five genes in the
  **Control** and **Treatment** groups.
- A summary table containing `Gene`, `Group`, `Mean_Expression`, and
  `SD`.
- The relevant R code, code output, and explanatory text.

# 6. Technical Check and Limitations

The code has been reviewed for consistency with the requested outputs:

- `pivot_longer()` creates the long-format data required for group-wise
  analysis.
- `group_by()` and `summarise()` calculate the requested mean expression
  and standard deviation.
- `ggplot()` with `geom_col(position = "dodge")` is sufficient to
  generate the requested grouped bar chart.
- `knitr::kable()` formats the requested summary data as an HTML table.
- The original Word document did **not** include explicit code for
  checking missing values; `str()` and `colSums(is.na())` were added to
  match the stated workflow.
- No statistical significance test is included because the source
  document does not request one.
- No biological conclusions are asserted because the dataset is
  fictional and intended for teaching.

> **Execution status:** The R code has been structurally checked, but it
> was **not executed in this environment because an R/Rscript runtime is
> not available here**. Therefore, this document does not claim that the
> Knit process was successfully executed. Run **Knit → Knit to HTML** in
> RStudio to verify the report in your local R environment.
