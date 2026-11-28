<!-- badges: start -->

[![CRAN Status](https://www.r-pkg.org/badges/version/planr)](https://cran.r-project.org/package=planr) [![CRAN Downloads](https://cranlogs.r-pkg.org/badges/grand-total/planr)](https://cranlogs.r-pkg.org/badges/grand-total/planr) [![CRAN download](https://cranlogs.r-pkg.org/badges/planr)](https://cran.r-project.org/package=planr)

<!-- badges: end -->

<!-- README.md is generated from README.Rmd. Please edit that file -->

# planr <img src="man/figures/logo.png" align="right" height="200"/>

## About

**Supply chain planning in R—without brittle spreadsheets.**

`planr` is a tidyverse-compatible toolkit for **Demand and Supply Planning and Sales & Operations Planning (S&OP)**. It replaces fragile, manual Excel formulas with fast, reproducible functions to project inventories, measure stock coverage, balance constrained supply, and generate Distribution Requirements Planning (DRP) replenishment schedules.

Designed around tidy data frames and vectorized time buckets (weekly or monthly), `planr` lets you model a single SKU to verify calculation logic—or scale the exact same pipeline across thousands of items and multi-echelon networks.

**What you can do with `planr`:**

-   **Project Inventories & Coverage:** Calculate forward-looking stock levels, translate units into days/weeks of supply, and flag safety stock breaches or overstock risks (`light_proj_inv()`, `proj_inv()`, `inv_to_cov()`, `proj_cov()`).

-   **Automate Replenishment (DRP):** Disaggregate monthly forecasts into weekly buckets and compute constrained or unconstrained order plans using safety stock targets, order frequencies, and minimum order quantities (`month_to_week()`, `month_to_weekx()`, `drp()`).

-   **Model Multi-Echelon & Constrained Networks:** Propagate supply bottlenecks, allocate scarce inventory across customers or regions, and track in-transit goods (`const_dmd()`, `alloc_dmd()`, `proj_git()`).

-   **Manage Short Shelf-Life (SSL) Risk:** Track batch age profiles against remaining shelf-life rules to spot expiry and write-off risks before they happen (`ssl()`).

There are currently **4 Domains** of functions :

| Domain | Core Question Answered | Key Functions |
|:---|:---|:---|
| 1\. Getting Started: Projected Stock & Coverage | How do I project stock, convert between units and days/weeks of supply, and flag min/max breaches? | `light_proj_inv()`, `proj_inv()`, `inv_to_cov()`, `proj_cov()` |
| 2\. Replenishment & Bucket Granularity (DRP) | How do I turn monthly demand into weekly buckets and compute order schedules with MOQ, frequency, and safety stock? | `month_to_week()`, `month_to_weekx()`, `drp()` |
| 3\. Multi-Echelon & Constrained Supply | How do stock limits and allocations propagate from an upstream supplier or DC to a downstream entity? | `const_dmd()`, `alloc_dmd()`, `proj_git()` |
| 4\. Perishable & Short Shelf-Life Stock | How do shelf-life limits and opening stock age profiles create expiry or blocked stock risks? | `ssl()`, `proj_inv()`, `drp()` |

In details:

-   **Calculation of projected inventories & coverages :**

    -   **simple calculation :** `light_proj_inv()`

    -   **calculation & analysis :** `proj_inv()`

-   **Calculation of projected inventories & constrained demand and allocation:**

    -   **calculation of constrained demand :** `const_dmd()`
    -   **allocation of a constrained demand :** `alloc_dmd()`

-   **Calculation of Replenishment Plan** (also called DRP) : `drp()`

-   **Breakdown of Monthly Demand into Weekly Buckets** :

    -   **by default breakdown evenly distributed :** `month_to_week()`
    -   **custom distribution :** `month_to_weekx()`

-   **Calculation of Short Shelf Life (SSL) stocks** : `ssl()`

-   **Projection of In Transit inventories** : `proj_git()`

-   **Conversions :**

    -   **of coverages into volumes** : `proj_cov()`

    -   **of projected volumes (inventories) into coverages** : `inv_to_cov()`

Calculations are performed at monthly or weekly buckets.

To learn how to use those functions, refer to the [Cheatsheets](https://niconguyen.quarto.pub/planr/) and the **Get Started** sections of the [website R planr](https://niconguyen.quarto.pub/planr/about.html)

In the parts [Gallery](https://niconguyen.quarto.pub/planr/gallery.html) and [Gallery Shiny](https://niconguyen.quarto.pub/planr/gallery_shiny.html) we can find some examples of visuals and **shiny apps** using this package.

## Installation

To install the CRAN version:

``` r
#install.packages("planr")
library(planr)
```

To install the latest development version from GitHub:

``` r
library(devtools)
#install_github("nguyennico/planr")

library(planr)
```

## Get started

This section introduces the different functions of the package **planr** through :

-   a simple demo on a few items

-   an application on a product portfolio

We will start with **a few functions to calculate projected inventories and coverages.**

### Projected Inventories & Coverages

> The 1st, basic (light) function : **light_proj_inv()**

-   Allows to **calculate quickly the projected inventories and coverages**:

    -   for a SKU
    -   a group of SKUs
    -   at an aggregated level (a Product Family for example)

-   To use it :

    -   [A simple demo](https://rpubs.com/nikonguyen/light_proj_inv_simple_demo)

    -   [Portfolio Calculation](https://rpubs.com/nikonguyen/light_proj_inv_portfolio_demo)

![Calculated Projected Inventories using light_proj_inv()](docs/light_proj_inv_table.png)

### Calculation & Analysis

> The 2nd function : **proj_inv()**

-   Allows to calculate the projected inventories and coverages

    -   and also to **analyze the projected values based on some parameters (targeted stocks min & Max)**.

-   Useful to filter the data later on and spot which SKU is below the safety stock or in an overstock situation.

    -   We easily can identify when it will be in this situation
    -   and how much, compared to those thresholds

-   To use it :

    -   [A simple demo](https://rpubs.com/nikonguyen/proj_inv_simple_demo)

    -   [Portfolio Calculation](https://rpubs.com/nikonguyen/proj_inv_portfolio_calculation)

![Calculated Projected Inventories using proj_inv()](docs/proj_inv_table.png)

> The 3rd function : **const_dmd()**

-   Allows to calculate the projected inventories and coverages, as well as the **Constrained Demand**, which is the **Demand which can be delivered, considering the actual projected inventories**.

-   Useful to provide to a customer (or a receiving entity) the actual Demand which can be fulfilled, and then to calculate the impact on their side.

    -   For example if an Entity 1 supplies and Entity 2 : the Constrained Demand of the Entity 1 becomes the possible Supply Plan to the Entity 2. We then can calculate the expected projected inventories of the Entity 2.

    -   Another usage can be to manage some Allocations : we capture in the initial Demand the full potential of Sales, and based on the projected inventories, we get the Constrained Demand.

-   To use it : here a [demo](https://rpubs.com/nikonguyen/const_dmd_demo)

![Calculated Projected Inventories and Constrained Demand using const_dmd()](docs/const_dmd_table.png)

### Replenishment Plan

A function to calculate a Replenishment Plan (also called DRP : Distribution Requirement Planning).

> The 4th function : **drp()**

-   Based on some parameters (safety stocks, frequency of supply, minimum order quantity) allows to **calculate a Replenishment Plan for an entity**, for example at a Distributor level, and Affiliate, a Regional Distribution Center,...

-   Also **useful in the scope of the S&OP (Sales & Operations Planning) process, to calculate a theoretical, unconstrained, Replenishment Plan**.

-   To use it :

    -   [a simple demo](https://rpubs.com/nikonguyen/drp_demo)

    -   [Portfolio calculation](https://rpubs.com/nikonguyen/drp_portfolio_demo)

![Calculated Projected Inventories and Replenishment Plan using drp()](docs/drp_table.png)

### Conversion Monthly to Weekly Bucket

> The 5th function : **month_to_week()**

-   Allows to **convert a Demand initially in Monthly buckets into Weekly buckets**.

    -   By default, it assumes that the Demand is evenly distributed for each week (i.e. 25% of the Demand for each week of the month).

-   We often generate monthly sales forecasts, and want to express this quantity into weekly bucket, to use it later on for the calculation of weekly projected inventories or a DRP for example.

-   To use it : [RPubs - Transformation of Monthly Demand into Weekly Demand](https://rpubs.com/nikonguyen/month_to_week_demo)

![](docs/monthly_to_weekly.png)

> The 5bis function : **month_to_weekx()**

-   Allows to **convert a Demand initially in Monthly buckets into Weekly buckets based on a custom pattern**.
-   Useful to get a more accurate :
    -   projection of inventories & coverages
    -   calculation of Replenishment Plan
-   To use it : [month_to_weekx demo](https://niconguyen.quarto.pub/planr/month_to_weekx.html)

![](docs/distribution_patterns.png)

### Short Shelf Life (SSL)

> The 6th function : **ssl()**

Allows to **calculate the projected Short Shelf Life quantities** from based on :

-   the details of Opening Inventories : at which Period of time will some stocks expire or won't have enough Remaining Shelf Life (RSL) for sale and will be blocked

-   the Demand Forecasts

This leads to :

-   a **more precise calculation of the projected inventories and DRP**

-   get a **summary view of the Obsolescence risks**, and **take some actions**

-   To use it : [SSL demo](https://rpubs.com/nikonguyen/ssl_demo)

![](docs/ssl_calculation.png)

### Projected In Transit

> The 7th function : **proj_git()**

Allows to **calculate the projected In Transit quantities** to one Entity and a defined product.

It takes into consideration :

-   the **current quantity in transit**

-   the **next (not shipped yet) quantity in transit**

    -   which could be calculated through a DRP for example

-   the **Transit Time**

It can be useful to :

-   monitor the total (local + in transit) projected inventories of one Entity

-   to run some simulations to optimize some DRP parameters & stocks levels

-   To use it : [Projected In Transit demo](https://rpubs.com/nikonguyen/proj_git_demo)

![](docs/projected_in_transit.png)

## Links

-   R Views: [Using R in Inventory Management and Demand Forecasting](https://rviews.rstudio.com/2022/10/20/projected-inventory-calculations-using-r-1/)

-   Posit / RStudio Data Science Meetup : [Supply Chain Management](https://www.youtube.com/watch?v=rzs6aSr4XoU)

-   ASCM : [S&OP and the Digital Supply Chain, using R & Python](https://www.ascm.org/ascm-insights/sop-and-the-digital-supply-chain/)

-   Get Started : [Demand and Supply Planning with R](https://rpubs.com/nikonguyen/972907)

-   DRP (Distribution Replenishment Planning) demo shiny app : [Demo DRP app (shinyapps.io)](https://niconguyen.shinyapps.io/DRP_Simulation_app/)

-   2 levels network demo shiny app : [2 Levels Network (shinyapps.io)](https://niconguyen.shinyapps.io/Two_Levels_Network/)

-   Portfolio Calculation of Projected Inventories : [RPubs - Demo Calculation Projected Inventories](https://rpubs.com/nikonguyen/projected_inventories_demo)

-   Allocation of Demand : [RPubs - presentation function alloc_dmd](https://rpubs.com/nikonguyen/planr_alloc_dmd)

## R book for Demand and Supply Planning

> Hey, do you want a book to learn how to master R in Supply Chain?

-   More info here : [Demand and Supply Planning with R](https://nguyennico.github.io/demand_and_supply_planning_with_R/)

![eBook Demand and Supply Planning using R](docs/cover.png){width="300"}

> Book Summary

Do you work in Supply Chain and are you looking for a way to perform easily some data processing, run demand and supply planning calculations and share your results into an interactive web app?

If yes, then this book is for you!

It provides a comprehensive, **hands-on guide to leverage the robust capabilities of the R** **statistical programming language** to **address the core demand and supply planning challenges**.

From data acquisition, cleaning and transformation to advanced statistical modeling, data visualization, and automation; you will learn how to **plan your demand and supply, balance your charge and capacity, model an End-to-End supply chain network**, and run different scenarios.

This book guides you through **practical applications of key R packages** for demand forecasting, inventory management, Distribution Requirements Planning (DRP), scenarios optimization and the **creation of dynamic (shiny) web apps**.

**R is a popular open-source programming language and is specifically designed for statistical computing, data analysis, and high-quality graphics.** It is widely used by researchers, data scientists, and statisticians for its extensive libraries and robust data visualization tools. R consistently ranks among the top 10 programming languages worldwide.

> Key Topics Covered in this book

-   **Data Processing and Visualization** : learn the techniques to import, transform and visualize diverse supply chain data sets with R, through famous packages such as `tidyverse`, `highcharter` or `reactable`.

-   **Automation** : break free from Excel constraints and reduce hours of manual work into a single script execution.

-   **Ready-to-Use scripts** : allowing you to plug-in your own data to perform classic Supply Chain calculations.

-   **Supply Planning and Inventory Management :** master methods to calculate projected inventories, stocks coverage, replenishment plans, constrained demand, and explore "what-if" scenarios using various functions from the R package `planr`.

-   **Demand Forecasting :** utilize R's statistical and machine learning libraries (e.g., `forecast`, `xgboost`) for predicting future demand.

-   **Optimization & Scenario Analysis :** use R to optimize resources allocation or capacity planning through the R package `lpSolve`.

-   **Analytics & Reporting :** create interactive reports and visualizations, web apps, using the R package `shiny` for better analysis and decision-making.

Designed for supply chain professionals, students, data analysts, and R users looking for practical applications, **this book creates the link between theoretical data science knowledge and real-world supply chain implementation**.

You will get the skills to develop efficient, custom, and **data-driven Demand & Supply planning solutions**.

Ready? Let's start!

> Some links about `planr` [R Consortium](https://r-consortium.org/) interview :

-   [R Consortium Supply Chain](https://r-consortium.org/posts/supply-chain-planning-with-r-an-interview-with-nicolas-nguyen-developer-of-the-planr-r-package/)

-   [R Consortium: "New from the R Consortium: an …" - Fosstodon](https://fosstodon.org/@RConsortium/116794560125829092)

-   [Post by \@rconsortium.bsky.social — Bluesky](https://bsky.app/profile/rconsortium.bsky.social/post/3movardd2yc2a)

-   [R Consortium on X](https://x.com/RConsortium/status/2069087490397569371)

-   [Reddit](https://www.reddit.com/r/rstats/comments/1ucon89/r_for_supply_chain_planning_and_the_planr_package/)

-   [LinkedIn](https://www.linkedin.com/posts/r-consortium_supply-chain-planning-with-r-an-interview-activity-7474851461915430913-7Xw0)
