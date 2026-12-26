

# Hierarchical Linear Models foR Psychologists

[![](https://img.shields.io/badge/Open%20Educational%20Resources-Compatable-brightgreen.png)](https://creativecommons.org/about/program-areas/education-oer/)
[![](https://img.shields.io/badge/CC-BY--NC%204.0-lightgray)](http://creativecommons.org/licenses/by-nc/4.0/)
[![](https://img.shields.io/badge/Language-R-blue.png)](http://cran.r-project.org/)

<sub>*Last updated 2026-12-26.*</sub>

This Github repo contains all lesson files for *Hierarchical Linear
Models in R*. The goal is to impart students with the basic tools to
construct, evaluate and compare various **(generalized) linear mixed
models, using
[`lme4`](https://cran.r-project.org/web/packages/lme4/index.html/)**,
based on Lesa Hoffman’s [*Longitudinal Analysis: Modeling Within-Person
Fluctuation and Change*](https://www.pilesofvariance.com/index.html).

These topics were taught in the graduate-level course ***Hierarchical
Linear Models for Psychologists*** (Psych Dep., Ben-Gurion University of
the Negev; Psych Dep., Tel-Aviv University). This course assumes basic
competence in R (importing, regression modeling, plotting, etc.), along
the lines of [*Practical Applications in R for
Psychologists*](https://github.com/mattansb/Practical-Applications-in-R-for-Psychologists).

> [!IMPORTANT]
>
> - This repo contains only materials relating to *Practical
>   Applications in R*, and does not contain any theoretical or
>   introductory materials.
> - Please note that some code does not work *on purpose*, to force
>   students to learn to debug.

## Setup

You will need:

1.  A fresh installation of [**`R`**](https://cran.r-project.org/)
    (preferably version 4.5.0 or above).
2.  [RStudio IDE](https://www.rstudio.com/products/rstudio/download/) or
    [Positron](https://positron.posit.co/download) (optional, but
    recommended).
3.  The following packages, listed by lesson:

| Lesson | Packages |
|:---|:---|
| [01 HLM basics](01%20HLM%20basics//) | `tidyverse`, `lmerTest`, `performance`, `parameters`, `merDeriv`, `emmeans`, `datawizard`, `sjPlot`, `afex` |
| [02 estimation and inference](02%20estimation%20and%20inference//) | `tidyverse`, `brms`, `stanli`, `loo`, `performance`, `parameters`, `datawizard`, `bayestestR`, `sjPlot`, `scales`, `lmerTest`, `glue` |
| [03 cross-level interactions and effect sizes](03%20cross-level%20interactions%20and%20effect%20sizes//) | `tidyverse`, `datawizard`, `lmerTest`, `performance`, `parameters`, `marginaleffects`, `scales`, `MSBMisc` |
| [04 growth models](04%20growth%20models//) | `tidyverse`, `lmerTest`, `parameters`, `performance`, `marginaleffects`, `MSBMisc`, `datawizard`, `scales`, `glue`, `ggplot2`, `lme4`, `nlme`, `glmmTMB`, `brms` |
| [05 within-person fluctuation models](05%20within-person%20fluctuation%20models//) | `tidyverse`, `datawizard`, `lmerTest`, `performance`, `parameters`, `MSBMisc` |
| [06 GLMMs](06%20GLMMs//) | `tidyverse`, `lme4`, `performance`, `parameters`, `marginaleffects`, `MSBMisc`, `haven`, `scales`, `glmmTMB`, `brms` |
| [07 multilpe random factors](07%20multilpe%20random%20factors//) | `tidyverse`, `patchwork`, `lmerTest`, `performance`, `parameters`, `marginaleffects`, `MSBMisc`, `mlmRev` |
| [08 ANOVA](08%20ANOVA//) | `tidyverse`, `datawizard`, `lmerTest`, `emmeans`, `afex`, `car`, `effectsize`, `patchwork`, `performance`, `statmod`, `see` |
| [09 misc](09%20misc//) | `tidyverse`, `lmerTest`, `performance`, `DHARMa`, `clubSandwich`, `scales`, `parameters`, `brms`, `tidyverse`, `datawizard`, `lmerTest`, `performance`, `parameters`, `mlmRev`, `brms`, `rstanarm` |

<details>

<summary>

<i>Installing R Packages</i>
</summary>

You can install all the R packages used by running:

    pak::repo_add(
      "https://mattansb.r-universe.dev",
      "https://seantalts.r-universe.dev"
    )

    # in alphabetical order:

    pak::pak(
      c(

        "cran::DHARMa", # 0.5.1
        "MSBMisc", # 0.0.1.15
        "cran::afex", # 1.5-1
        "cran::brms", # 2.24.1
        "cran::car", # 3.1-5
        "cran::clubSandwich", # 0.7.1
        "cran::easystats", # 0.7.7
        "cran::emmeans", # 2.0.5
        "cran::glmmTMB", # 1.1.15.2
        "cran::glue", # 1.8.1
        "cran::lme4", # 2.1-0
        "cran::lmerTest", # 3.2-1
        "cran::loo", # 2.10.1
        "cran::marginaleffects", # 1.0.0
        "cran::merDeriv", # 0.2-6
        "cran::mlmRev", # 1.0-9
        "cran::nlme", # 3.1-173
        "cran::patchwork", # 1.3.2
        "cran::rstanarm", # 2.32.2
        "cran::scales", # 1.4.0
        "cran::sjPlot", # 2.9.0
        "stanli", # 0.44.1
        "cran::statmod", # 1.5.2
        "cran::tidyverse" # 2.0.0

      )
    )

</details>

------------------------------------------------------------------------

### Acknowledgements

Materials developed with Yael Bar-Shachar.
