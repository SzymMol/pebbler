pebbler usage examples
================

<!-- render this file for github with -->

<!-- rmarkdown::render("vignettes/usage_examples.Rmd") -->

The goal of this vignette is to provide usage examples of ‘pebbler’.

We provide two examples:

1.  Reproduction of results from Mol et al. (2024)
2.  Comparison of multiple datasets

# 1 Reproduction of results from Mol et al. (2024)

Mol et al. (2024) (<https://doi.org/10.14241/asgp.2024.11>) introduces
the use of Principal Component Analysis (PCA) in pebbles grain
morphometry.

In this demonstration, we aim to:

- reproduce PCA biplots (Figs 7, 8 from Mol et al., 2024)
- reproduce principal component eigenvalues and eigenvectors (Tables A1,
  A2 from Mol et al., 2024)
- apply Linear Discriminant Analysis (LDA) to the same input data

Data can be downloaded from Zenodo
(<https://doi.org/10.5281/zenodo.23438681>).

## 1.1 Pebbler initialization

Run the following commands in the R console:

    library(pebbler)
    run_pebbler()

## 1.2 Data input

### 1.2.1 Load file

After calling `run_pebbler()`, you will see the app on your screen:

<img src="graphics/pebbler_start.png" width="700"/>

Now, click “Browse…” and select your file. We use
`witow_data_excl_outliers.csv` from paper’s [Zenodo
repository](https://doi.org/10.5281/zenodo.23438681)

A valid input file for ‘pebbler’ has to:

- be a `*.csv` file
- have `,` as the column separator
- have `.` as the decimal separator

### 1.2.2 Choose variables for analysis

When your input file is loaded, you can choose variables:

<img src="graphics/pebbler_choose_vars.png" width="700"/>

Variables meaning:

- “Active variables” are numerical values used to train the model (PCA
  or LDA). At least two active variables have to be selected.
- A “grouping variable” works as a label and does not affect PCA
  results, but is essential for supervised learning (e.g., LDA).
- “Supplementary variables” are passive numerical values. They are not
  used to train the model, but are projected on the model results. The
  same column cannot be both active and passive.
- “Top-level dataset identifier” is used to perform comparison between
  datasets. It will be explained later in this file (chapter 2).

Click “Apply variables” button and move to “Preprocessing” tab. The
program will display an error message if something is wrong with your
data (e.g., missing data).

## 1.3 Data preprocessing

### 1.3.1 Choose columns for preprocessing

Preprocessing procedures will be applied only for selected active or
supplementary columns.

### 1.3.2 Choose preprocessing procedures

Preprocessing options can be chosen separately for active and
supplementary columns. Selected preprocessing procedures
(log<sub>10</sub>, z-score or centered log-ratio) are applied
sequentially. Data transformations are performed after clicking “Apply
preprocessing” button.

<img src="graphics/pebbler_preprocessing.png" width="700"/>

### 1.3.3 Inspect your data

Data after preprocessing can be validated using:

- Transformed data plots
- Preprocessing logs:
  - `$time` system time of preprocessing execution
  - `$cols_act` active columns preprocessed
  - `$clr_act`, `$log10_act`, `$zscore_act` preprocessing procedures
    applied for active columns
  - `$cols_supp` supplementary columns preprocessed
  - `$clr_supp`, `$log10_supp`, `$zscore_supp` preprocessing procedures
    applied for supplementary columns

<img src="graphics/pebbler_preprocessing_plots.png" width="700"/>

### 1.3.4 Preprocessing remarks

- We recommend performing preprocessing by clicking “Apply
  preprocessing” button only once and then moving immediately to “PCA”
  or “LDA” tabs.
- You can skip the preprocessing stage entirely and run “PCA” and “LDA”
  on unpreprocessed data.
- If you make a mistake in preprocessing, you can use “Undo
  preprocessing” button. It restores original data.
- We strongly discourage doing preprocessing tranformations twice
  without explicitly restoring original data using “Undo preprocessing”.
  “Apply preprocessing” always operates on original data, therefore
  preprocessing effects do not cumulate between sequential button
  clicks.

## 1.4 PCA

### 1.4.1 Run PCA

<img src="graphics/pebbler_pca_start.png" width="700"/>

- You can use these checkboxes to change the orientation of principal
  components (PC) vectors. By default, the orientation of a PC vector is
  selected such that the vector component with the largest absolute
  value is positive.
- After clicking “Run PCA”, PCA on preprocessed data is computed using
  `pebbler::run_pca()`.

### 1.4.2 PCA biplot

After obtanining PCA results, a biplot is generated. The content of the
chart is controlled with a panel:

<img src="graphics/pebbler_pca_biplot_control.png" width="700"/>

- “Variable on x axis” and “Variable on y axis” can be chosen from
  principal components
- “Vectors and points scaling” supports two options:
  - “Raw eigenvectors and PCA scores”
  - “Loadings and standardized PCA scores”
- “Interactive plot mode …” allows performing measurements of angles and
  distances between centroids

A biplot is a convenient visualization of matrix decomposition (e.g.,
Gabriel, 1971). Let us assume that $\boldsymbol{X}$ is a mean-centered
matrix with data with dimension $n \times p$. Singular value
decomposition (SVD) can be utilized to construct a PCA biplot, i.e.,
$$\boldsymbol{X} = \boldsymbol{U}\boldsymbol{S}\boldsymbol{V}^\top$$
where $\boldsymbol{U}\in \mathbb{R}^{n\times n}$,
$\boldsymbol{V}\in \mathbb{R}^{p\times p}$ are unitary matrices and
$\boldsymbol{S}\in \mathbb{R}^{n\times p}$ is the diagonal matrix of
non-negative singular values.

- The columns of $\boldsymbol{V}$ are called principal directions or
  principal axes or eigenvectors.
- The columns of $\boldsymbol{U}\boldsymbol{S}$ are called principal
  components or scores.

To overcome the problem of different magnitude of variance in different
principal directions, standarization can be introduced (see
<https://stats.stackexchange.com/questions/134282/relationship-between-svd-and-pca-how-to-use-svd-to-perform-pca>
for additional explanation of the formulas below).

- Loadings are columns of $\boldsymbol{V}\boldsymbol{S}^\top/\sqrt{n-1}$
- Standardized PCA scores are obtained with equation
  $\sqrt{n-1}\boldsymbol{U}$

### 1.4.3 PCA biplot visualization options

Pebbler allows saving the biplot generated using “Export PCA biplot”
button. The following output file formats are supported: `*.png`,
`*.jpeg`, `*.tiff`, `*.pdf`, `*.svg`.

Graphical options of the biplot are controlled with a panel:

<img src="graphics/pebbler_pca_biplot_graphics_control.png" width="700"/>

Figs 7, 8 from Mol et al. (2024) can be reproduced using flipped PC3,
“Raw eigenvectors …” scaling and a careful choice of graphical options.

### 1.4.4 PCA scree plot

<img src="graphics/pebbler_pca_scree_plot.png" width="700"/>

A scree plot visualizes the amount of variance explained by each
principal component. A broken-stick method can be used to determine the
number of significant principal components in the dataset analyzed
(e.g., Jackson, 1993).

Broken-stick value ($b_k$) for $k$-th principal component in a PCA with
total $p$ components is calculated using formula
$$b_k = \frac{1}{p}\sum_{i=k}^{p}\frac{1}{k}$$

The broken-stick curve visibility can be controlled using “Show broken
stick” checkbox. “Export scree biplot” button saves the scree plot to a
file with selected format.

### 1.4.5 Eigenvalues

<img src="graphics/pebbler_pca_eigenvalues.png" width="700"/>

A table with eigenvalues ($\lambda_k$), the percent of variance
explained by each component ($\%\lambda_k$), and broken-stick values
($b_k$) is given. The table can be exported to `*.csv` file using
“Export eigenvalues table” button. Results presented above reproduce
Tab. A1 from Mol et al. (2024).

For singular value $\boldsymbol{S}_{k,k}$, the corresponding eigenvalue
$\lambda_k$ is calculated using
$$\lambda_k = \frac{(\boldsymbol{S}_{k,k})^2}{n-1}$$ The percent of
variance explained by each component is obtained as
$$\%\lambda_k = \frac{\lambda_k}{\sum_{i=1}^p \lambda_i}$$ Eigenvalues
in PCA (for centered data) computed with SVD method or covariance matrix
eigendecomposition method are identical.

``` r
data('witow', package = 'pebbler')
dat <- witow
roles <- list(active = c('a', 'b', 'c', 'mass'),
               group = 'lithotype',
               supp = 'hgt_min')

X <- dat[roles$active] # chose data columns
X <- scale(X, center = TRUE, scale = TRUE) # preprocessing: center and scale

eigvals_svd <- svd(X)$d^2/(nrow(X)-1)
eigvals_cov <- eigen(cov(X))$values
abs_error <- max(abs(eigvals_cov - eigvals_svd)) # check accuracy
print(abs_error) 
#> [1] 2.04281e-14
```

### 1.4.6 Eigenvectors

<img src="graphics/pebbler_pca_eigenvectors.png" width="700"/>

A table with eigenvectors ($\vec{v}_k$ = PC<sub>k</sub>) in columns is
given. The table can be exported to `*.csv` file using “Export
eigenvectors table” button. Results presented above reproduce Tab. A2
from Mol et al. (2024).

The table above is equivalent to matrix $\boldsymbol{V}$ with columns
$\vec{v}_k$ for $k=1, \ldots, p$. Columns of $\boldsymbol{V}$ are
pairwise orthonormal, so $\boldsymbol{V}$ itself is a unitary matrix.
Scores $\boldsymbol{U}\boldsymbol{S}$ can be obtained as
$$\boldsymbol{X}\boldsymbol{V} = \boldsymbol{U}\boldsymbol{S}$$
Intuitively, it means that matrix $\boldsymbol{V}$ rotates original
coordinates $\boldsymbol{X}$ to the frame of reference given by
principal components. Conversely, $\boldsymbol{V}^\top$ maps principal
component scores to original coordinates, i.e.,
$\boldsymbol{X} = \boldsymbol{U}\boldsymbol{S}\boldsymbol{V}^\top$.

``` r
## pebbler::run_pca(...) calculates scores and eigenvectors as below
fit <- stats::prcomp(X, center = TRUE, scale. = FALSE)
sc <- fit$x # scores U*%*S
ev <- fit$rotation # eigenvectors in columns V

abs_error <- max(abs(as.matrix(sc)%*%t(ev) - X)) # check decomposition accuracy
print(abs_error) 
#> [1] 8.881784e-15
```

Moreover, PC<sub>k</sub> coefficients have a natural interpretation
based on the properties outlined above. Let $\vec{x}$ be a row of
$\boldsymbol{X}$, then

$$\text{score } PC_k = \vec{x} \boldsymbol {\cdot} \vec{v}_k = \sum_{i=1}^p x_i \boldsymbol{V}_{i, k} = \sum_{i=1}^p \boldsymbol{V}_{i, k} x_i$$
Therefore, eigenvectors coefficients can be interpreted as the
contributions of original variables values to the respective PC score.

<!-- We take the basis vector associated with PC~k~  -->

<!-- $$ -->

<!-- \vec{e}_k^{PC} =  -->

<!-- \begin{pmatrix} -->

<!-- \underbrace{\begin{matrix}0 & \ldots & 0\end{matrix}}_{k-1 \text{ times}}  -->

<!-- & 1 &  -->

<!-- \underbrace{\begin{matrix}0 & \ldots & 0\end{matrix}}_{p-k \text{ times}} -->

<!-- \end{pmatrix} -->

<!-- $$ -->

<!-- Let us notice that -->

<!-- $$ -->

<!-- \vec{e}_k^{PC} \cdot \boldsymbol{V}^\top = \vec{v}_k^\top = \sum_{i=1}^p \boldsymbol{V}_{i, k} \cdot \vec{e}_i^{var} -->

<!-- $$ -->

<!-- where $\vec{e}_i^{var}$ are basis vectors in the original variables space.  -->

<!-- Therefore, we can "model" principal components as a sum of original variable  -->

<!-- vectors with coefficients from respective eigenvectors. -->

<!-- It gives a natural interpretation on the contribution of original variables  -->

<!-- to principal components.  -->

<!-- $$ -->

<!-- PC_k = \sum_{i=1}^p \boldsymbol{V}_{i, k} \cdot -->

<!-- \begin{pmatrix} -->

<!-- \underbrace{\begin{matrix}0 & \ldots & 0\end{matrix}}_{i-1 \text{ times}} -->

<!-- & 1 & -->

<!-- \underbrace{\begin{matrix}0 & \ldots & 0\end{matrix}}_{p-i \text{ times}} -->

<!-- \end{pmatrix} -->

<!-- $$ -->

### 1.4.7 Supplementary vectors

<img src="graphics/pebbler_pca_supp_vectors.png" width="700"/>

A table with supplementary variable vectors ($\vec{s}_k$) in rows is
given. The table can be exported to `*.csv` file using “Export
supplementary variables vectors table” button. Results presented above
reproduce Tab. A2 from Mol et al. (2024).

The $i$-th component of the $k$-th supplementary variable vector is
calculated as Pearson correlation coefficient between the $i$-th column
of PCA scores and the original values of $k$-th supplementary variable.
$$\vec{s}_{k, i} = corr(\left(\boldsymbol{U}\boldsymbol{S}\right)_{\cdot, i}, \boldsymbol{X}^{sup}_{\cdot, k})$$
Because of the fact that Pearson correlation coefficient is invariant
under positive multipliers scaling, identical values are obtained when
standardized PCA scores are used instead of raw PCA scores.

Components of $\vec{s}_{k}$ can also be calculated using other formulas
(Grafellman and Aluja-Banet, 2003) for standardized PCA scores and
standardized supplementary values $\boldsymbol{X}^{sup}_{\cdot, k}$.
$$\boldsymbol{F} = \sqrt{n-1}\boldsymbol{U} \\
\vec{s}_{k} = \frac{1}{(n-1)} \boldsymbol{F}^\top \boldsymbol{X}^{sup}_{\cdot, k} \\ 
\vec{s}_{k} = (\boldsymbol{F}^\top \boldsymbol{F})^{-1} \boldsymbol{F}^\top \boldsymbol{X}^{sup}_{\cdot, k}$$

``` r
## different methods of supplementary vectors calculation
print(cor(sc[, 1:4], dat[roles$supp]))
#>         hgt_min
#> PC1  0.10562684
#> PC2 -0.08008007
#> PC3  0.02738935
#> PC4 -0.03382808
f <- as.matrix(t(t(sc) / fit$sdev)) # standardized scores
print(t(f) %*% scale(dat[roles$supp]) / (nrow(f) - 1))
#>         hgt_min
#> PC1  0.10562684
#> PC2 -0.08008007
#> PC3  0.02738935
#> PC4 -0.03382808
print(solve(t(f)%*%f)%*%t(f)%*%scale(dat[roles$supp]))
#>         hgt_min
#> PC1  0.10562684
#> PC2 -0.08008007
#> PC3  0.02738935
#> PC4 -0.03382808
```

### 1.4.8 PCA scores

A table with PCA scores ($\boldsymbol{U}\boldsymbol{S}$) is given. For
each observation, PCA scores are displayed as rows of the table. The
table can be exported to `*.csv` file using “Export scores table”
button.

### 1.4.9 PCA loadings

<img src="graphics/pebbler_pca_loadings.png" width="700"/>

Pebbler displays a table with PCA loadings. The table can be exported to
`*.csv` file using “Export loadings table” button.

The values in the table are equivalent to columns of
$\boldsymbol{V}\boldsymbol{S}^\top/\sqrt{n-1}$. In practice, PCA
loadings are obtained as the product of eigenvectors ($\vec{v}_k$) and
square roots of their respective eigenvalues ($\sqrt{\lambda_k}$).

``` r
## pebbler::run_pca(...) calculates loadings and standardized scores as below
l <- t(t(ev) * fit$sdev) # loadings
sc_std <- t(t(sc) / fit$sdev) # standardized scores
```

Loadings represent covariances between original variables and
standardized components
(<https://stats.stackexchange.com/questions/143905/loadings-vs-eigenvectors-in-pca-when-to-use-one-or-another>).

``` r
## check covariance accuracy
abs_error <- max(abs(l - cov(X, sc_std))) 
print(abs_error)
#> [1] 4.671263e-14
```

The length of a vector $\vec{r}_k$ ($k$-th row in PCA loadings table)
approximates the standard deviation of the respective variable. To
demonstrate this, let us notice that
$$\boldsymbol{V}\boldsymbol{S}^\top/\sqrt{n-1} \boldsymbol{\cdot} (\boldsymbol{V}\boldsymbol{S}^\top/\sqrt{n-1})^\top = \\
\frac{1}{n-1} \boldsymbol{V} \boldsymbol{S}^\top \boldsymbol{S} \boldsymbol{V}^\top = \\
\frac{1}{n-1} \boldsymbol{V} \boldsymbol{S}^\top \boldsymbol{U}^\top \boldsymbol{U} \boldsymbol{S} \boldsymbol{V}^\top = \\
\frac{1}{n-1} \boldsymbol{X}^\top \boldsymbol{X} = \\
cov(\boldsymbol{X})$$ Therefore,
$$||\vec{r}_k|| = \sqrt{\vec{r}_k\boldsymbol{\cdot}\vec{r}_k} = 
\sqrt{cov(\boldsymbol{X})_{k, k}} = 
\sqrt{var(\boldsymbol{X}_{., k})}$$

``` r
## check standard deviation accuracy
print(abs(sqrt(sum(l[1, ]^2)) - sqrt(var(X[, 1]))))
#> [1] 8.65974e-15
```

Moreover, the cosine of the angle between two vectors approximates
Pearson correlation coefficient between the respective quantities.
$$\cos(\vec{r}_i, \vec{r}_j) = 
\frac{\vec{r}_i\boldsymbol{\cdot}\vec{r}_j}{||\vec{r}_i|| \cdot ||\vec{r}_j||} =
\frac{cov(\boldsymbol{X})_{i, j}}{\sqrt{var(\boldsymbol{X}_{., i})} \cdot \sqrt{var(\boldsymbol{X}_{., j})}} = 
corr(\boldsymbol{X}_{., i}, \boldsymbol{X}_{., j})$$

``` r
## check correlation accuracy
cos_12 <- l[1, ]%*%l[2, ] / (sqrt(sum(l[1, ]^2))*sqrt(sum(l[2, ]^2)))
print(abs(cos_12 - cor(X[, 1], X[, 2])))
#>              [,1]
#> [1,] 1.332268e-15
```

### 1.4.10 PCA standardized scores

A table with PCA standardized scores ($\sqrt{n-1}\boldsymbol{U}$) is
given. The table can be exported to `*.csv` file using “Export
standardized scores table” button. PCA standardized scores represent
positions of data points in the principal axes frame of reference
normalized to unit variance.

## 1.5 LDA

### 1.5.1 Run LDA

<img src="graphics/pebbler_lda_start.png" width="700"/>

- You can use these checkboxes to change the orientation of linear
  discriminant (LD) vectors.
- After clicking “Run LDA”, LDA on preprocessed data is computed using
  `pebbler::run_lda()`.

### 1.5.2 LDA biplot

After obtaining LDA results, a biplot is generated. The content of the
chart is controlled with a panel:

<img src="graphics/pebbler_lda_biplot_control.png" width="700"/>

- “Variable on x axis” and “Variable on y axis” can be chosen from
  linear discriminants
- “Interactive plot mode …” allows performing measurements of angles and

Let us assume that $\boldsymbol{X}\in\mathbb{R}^{n \times p}$ is a
matrix with data (individual observations in rows). Each observation is
labeled (belongs to a class or group) and there are $m$ classes (groups)
in total. LDA calculation is based on the eigendecomposition of matrix

$$\boldsymbol{S}_w^{-1} \boldsymbol{S}_b$$ where $\boldsymbol{S}_w$ is
the within-group scatter matrix and $\boldsymbol{S}_b$ is the
between-group scatter matrix.

The eigendecomposition of $\boldsymbol{S}_w^{-1} \boldsymbol{S}_b$ gives
$\min(p, m-1)$ eigenvalues ($\lambda_k$) and eigenvectors. Columns in
matrix $\boldsymbol{C}$ are eigenvectors scaled by $\sqrt{n-m}$.
Contrary to PCA, columns in $\boldsymbol{C}$ may not be orthogonal.

In LDA biplot,

- rows of $\boldsymbol{C}$ are plotted as original variable vectors
- points plotted represent LDA scores (rows in
  $(\boldsymbol{X} - \bar{\mu}_{prior})\boldsymbol{C}$ where
  $\bar{\mu}_{prior}$ is the prior-weighted average of the class means)

``` r
## pebbler::run_lda(...) calculates scores and discriminant coefficients as below
fit <- MASS::lda(x = X, grouping = t(dat[roles$group]), CV = FALSE)
sc <- predict(fit)$x # scores
s <- fit$scaling # unstandardized discriminant coefficients

## check accuracy of LDA scores 
print(max((abs((X - colSums(fit$prior * fit$means)) %*% s - sc))))
#> [1] 8.881784e-16
```

### 1.5.3 LDA biplot visualization options

Pebbler allows saving the biplot generated using “Export LDA biplot”
button. The following output file formats are supported: `*.png`,
`*.jpeg`, `*.tiff`, `*.pdf`, `*.svg`. Graphical options of the biplot
are controlled with a panel similar to the one accompanying PCA biplot.

### 1.5.4 Singular values

<img src="graphics/pebbler_lda_singular_values.png" width="700"/>

A table with singular values ($\sqrt{\lambda_k}$) and the percent of the
ratio of between-class variance and within-class variance explained by
each discriminant ($\%tr_k$) is presented. The table can be exported to
`*.csv` file using “Export singular values table” button.

The percent of the ratio of between-class variance and within-class
variance is obtained as
$$\%tr_k = \frac{\lambda_k}{\sum_{i=1}^{\min(p, m-1)} \lambda_i} = 
\frac{\lambda_k}{tr(\boldsymbol{S}_w^{-1} \boldsymbol{S}_b)}$$

### 1.5.5 Discriminant coefficients

<img src="graphics/pebbler_lda_coefs.png" width="700"/>

A table with linear discriminants in columns is given. The table can be
exported to `*.csv` file using “Export scaling table” button.

The table above is equivalent to matrix $\boldsymbol{C}$ with columns
$\vec{c}_k$ for $k=1, \ldots, \min(p, m-1)$. Matrix $\boldsymbol{C}$
projects centered original coordinates
$\boldsymbol{X} - \bar{\mu}_{prior}$ to the frame of reference given by
linear discriminants.

Let $\vec{x}$ be a row of $\boldsymbol{X} - \bar{\mu}_{prior}$, then

$$\text{score } LD_k = \vec{x} \boldsymbol {\cdot} \vec{c}_k = \sum_{i=1}^p x_i \boldsymbol{C}_{i, k}$$
Therefore, the coefficients in columns of $\boldsymbol{C}$ can be
interpreted as the contributions of original variables values to the
respective LD score.

### 1.5.6 Supplementary vectors

<img src="graphics/pebbler_lda_supp_vectors.png" width="700"/>

A table with supplementary variable vectors ($\vec{s}_k$) in rows is
given. The table can be exported to `*.csv` file using “Export
supplementary variables vectors table” button.

The $i$-th component of the $k$-th supplementary variable vector is
calculated as Pearson correlation coefficient between the $i$-th column
of LDA scores and the original values of $k$-th supplementary variable.
$$\vec{s}_{k, i} = corr\left(\left((\boldsymbol{X} - \bar{\mu}_{prior})\boldsymbol{C}\right)_{\cdot, i}, \boldsymbol{X}^{sup}_{\cdot, k}\right)$$

### 1.5.7 LDA scores

A table with LDA scores
($(\boldsymbol{X} - \bar{\mu}_{prior})\boldsymbol{C}$) is given. The
table can be exported to `*.csv` file using “Export scores table”
button. LDA scores represent positions of data points in the linear
discriminants frame of reference.

# 2 Comparison of multiple datasets

# References

1.  Witów paper
2.  Dataset
3.  Gabriel 1971
4.  <https://stats.stackexchange.com/questions/134282/relationship-between-svd-and-pca-how-to-use-svd-to-perform-pca>
5.  <https://stats.stackexchange.com/questions/143905/loadings-vs-eigenvectors-in-pca-when-to-use-one-or-another>
6.  Jackson 1993, <https://www.jstor.org/stable/1939574?seq=1>
7.  Grafellman 2003
