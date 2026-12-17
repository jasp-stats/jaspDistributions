# jaspDistributions Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
> 
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md)
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspModuleTemplate (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Fixed`, etc.). 
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)`). 
> * **Format Categories:** >   * **Added:** New template features, QML examples, or build tools.
>   * **Changed:** Updates to default configurations, boilerplate code, or dependencies. 
>   * **Fixed:** Bug fixes in the build pipeline, R wrappers, or QML layouts.
>   * **Deprecated / Removed:** Outdated template components or legacy code.


---

# jaspDistributions (development version)
## Changed
* Upgrade `DistributionS7` to 0.1.6
    * Better plotting, added MSE, some correctness fixes
* Continuous distributions now share a single analysis menu. 
    * new distributions: SHASH, shifted distributions (3-parameter Weibull, ...), ...
    * distribution tables
    * additional estimators (MSE)
    * bootstrap confidence intervals
    * more distributions can use known analytic formulas for point estimates and CIs
    * better care taken when estimating parameters via optimization
    * option to hold some parameters fixed while estimating others
    * better clarity regarding goodness of fit tests, with additional options such as testing a fit on different data than what was used for estimating the parameters, bootstraped p-values
    * model fit tables (log likelihood, AIC, BIC)
    * upgraded distribution plots. Generally, the plots should look better now. An arbitrary number of points or intervals can be displayed for the distribution, with an option to customize color scheme of the highlighted regions. 

## Removed
* The following features of the former per-distribution analyses are not part of the new continuous distribution menu:
    * explanatory text, and the display of the parameters, support, and moments of the distribution
    * table of the observed moments
    * histogram and empirical cumulative distribution plot of the data alone (without the distribution)
    * selection of the individual goodness-of-fit tests
    * the descriptives table now shows n, mean, standard deviation, minimum, and maximum, and is off by default
* The R functions of the former per-distribution analyses of continuous distributions (e.g., `LDgamma()`, `LDweibull()`) are removed; use `ContinuousDistribution()` instead.

# jaspDistributions (0.97.3)
## Added
* SHASH distribution added to compare distributions menu.

## Fixes
* Shapiro-Wilk and Shapiro-Francia tests crashed the analysis for the Normal distribution when sample sizes were larger than 5000. Now they return an empty value with an info footnote.
* Compare distributions: Student T distribution had missing parameters location and scale, and could not be initialized. This is now fixed.
* Gaussian (univariate) and Learn Statistics normal distribution: the standard errors of the variance and the precision (tau) were too small by a factor of sqrt(n) because the square root was missing in the asymptotic standard error (sigma^2 * sqrt(2 / n) and sqrt(2 / n) / sigma^2). The standard errors of mu, sigma and kappa were correct.
## Changed
* Upgrade `DistributionS7` to 0.1.4
    * This update provides a new distribution (SHASH)
* Upgraded `DistributionS7` to 0.1.3
    * This update fixes bootstrapping goodness of fit tests, and makes them a little bit more robust
* Distribution specification in compare distributions menu avoids loading many QML components
    * This is a cosmetic change from a user perspective but improves performance and simplifies syntax


---

# jaspModuleTemplate 0.2.0
## Added
* Added NEWS.md
* Added workflow to remind users to update their `NEWS.md`.
* Added workflow to auto-bump version when user does not do so.

---

# jaspModuleTemplate 0.1.0

## Added
* Initial examples to showcase JASP module development

## Changed
* Use best practices for checking input ([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)).
* The main results table now defaults to displaying 95% Confidence Intervals for effect sizes.

## Fixed
* Remove deprecated dependencies from qml files ([Issue #14](https://github.com/jasp-stats/jaspModuleTemplate/issues/14)).
