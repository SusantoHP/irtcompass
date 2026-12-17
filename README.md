<table>
<tr>
<td width="210" align="center" valign="middle">
  <a href="https://github.com/SusantoHP/irtcompass">
    <img src="inst/app/www/kompas.svg" alt="Logo IRTcompass" width="180">
  </a>
</td>
<td valign="middle">

<h1>IRTcompass</h1>

<p><b>Interactive Item Response Theory (IRT) Analysis with Decision Support</b></p>

<p>Provides Item Response Theory (IRT) analysis for dichotomous, polytomous, and mixed-format response data using unidimensional and multidimensional models. Item parameters are estimated through <b>mirt</b> (Chalmers, 2012) with configurable item parameter priors, supporting 1PL (Rasch), 2PL, 3PL, and 4PL for dichotomous items and GRM, GPCM, and PCM for polytomous items, including noncompensatory variants PC2PL and PC3PL. Model comparison uses information criteria and the M2/C2 goodness-of-fit test. Unidimensionality is assessed via MAP, EVR, ECV, and the DETECT index, and local independence via Yen's Q3 and the LD chi-square statistic. The package further provides ability estimation with multidimensional profile scoring, score conversion, DIF analysis with anchor items and multiplicity control, Wright maps, multidimensional TIF and standard error maps, decision support narratives driven by user-adjustable thresholds, analysis sessions with save/restore and auto-save, and multi-page PDF reports for researchers, test developers, teachers, and students.</p>

<p>
  <img src="https://img.shields.io/badge/R-%3E%3D%204.1.0-4f46e5?style=flat-square&logo=r&logoColor=white" alt="R >= 4.1.0">
  <img src="https://img.shields.io/badge/License-GPL--3-10b981?style=flat-square" alt="GPL-3">
  <img src="https://img.shields.io/badge/version-0.1.0-8b5cf6?style=flat-square" alt="Version 0.1.0">
  <img src="https://img.shields.io/badge/Shiny-Interactive-06b6d4?style=flat-square&logo=rstudio&logoColor=white" alt="Shiny interactive app">
</p>

</td>
</tr>
</table>

## Application Preview

<p align="center">
  <img src="inst/app/www/beranda.svg" alt="Tampilan halaman awal aplikasi IRTcompass" width="100%">
</p>

<p align="center"><i>Halaman awal aplikasi IRTcompass (Beranda) — IRT analysis, decision support, visualization, and session management in one interactive workspace.</i></p>

## Key Features

- **Models:** 1PL (Rasch), 2PL, 3PL, 4PL, GRM, GPCM, PCM, and noncompensatory variants PC2PL and PC3PL — unidimensional and multidimensional, with or without configurable Bayesian priors.
- **Model comparison & fit:** AIC, BIC, SABIC, HQ, log-likelihood, M2/C2, CFI, TLI, SRMR, and RMSEA.
- **Assumption checks:** Unidimensionality (MAP, EVR, ECV, DETECT), parallel analysis and scree plot, local independence (Yen's Q3 and LD chi-square).
- **Scoring & DIF:** Ability estimation (EAP, MAP, ML, WLE), score conversion, DIF analysis with anchor items and multiplicity control.
- **Visualization & reporting:** ICC, IIF, TIF and SEM curves, Wright map, interactive multidimensional 2D/3D surfaces, automated narrative interpretations, and multi-page PDF reports.
- **Sessions & AI:** Save/load and auto-save analysis sessions, optional AI interpretation and chat (user-supplied API key; AI never alters statistical results).

## Installation

```r
# From CRAN (after release):
# install.packages("irtcompass")

# From GitHub:
# install.packages("remotes")
remotes::install_github("SusantoHP/irtcompass")
```

## Usage

```r
library(irtcompass)
irtcompass()
```

## Citation

```r
citation("irtcompass")
```

## Developers

Hari Purnomo Susanto (author, maintainer), Ari Setiawan, Syarief Fajaruddin, Mega Isvandiana Purnamasari, Faturahman, Mobinta Kusuma, and Johri Sabaryati (contributors).

## Links

- GitHub: <https://github.com/SusantoHP/irtcompass>
- Issues: <https://github.com/SusantoHP/irtcompass/issues>

## License

GPL-3
