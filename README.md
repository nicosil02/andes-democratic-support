# More Disconnected than Discontented: replication code

R code for the article "More Disconnected than Discontented: Latent Types of Democratic Support in the Andes, 2020–2024" (Nicolas Silva Andújar). It harmonises three Latinobarómetro waves (2020, 2023 and 2024) for Bolivia, Colombia, Ecuador and Peru, estimates a three-class latent class model of democratic support and relates the classes to their predictors with the two-step estimator of Bakk and Kuha (2018).

## Data

The Latinobarómetro microdata are free to download from the Corporación Latinobarómetro (https://www.latinobarometro.org) but cannot be redistributed, so they are not in this repository. Download the three files below and place them in `data/raw/` with these paths:

| Wave | Path expected by the code |
|---|---|
| 2020 | `data/raw/latinobarometro-2020-esp-r-rds-v-0/Latinobarometro_2020_Esp_Rds_v1_0.rds` |
| 2023 | `data/raw/latinobarometro-2023-rds-v1-0/Latinobarometro_2023_Esp_Rds_v1_0.rds` |
| 2024 | `data/raw/lb2024/Latinobarometro_2024_Csv_esp_v20250817.csv` |

The Economist Intelligence Unit scores used in Figure 1 are typed into `R/14_eiu_cultura.R` from the published Democracy Index reports.

## Running the code

Run every script from the repository root, in this order. Scripts 04 and 05 create the intermediate files in `data/`; every later script reads them.

| Script | What it does | Article |
|---|---|---|
| `R/04_datos_3olas.R` | Harmonises the three waves for the four countries | Table A1 |
| `R/05_lca.R` | Latent class models with 1–5 classes | Table 1 |
| `R/dos_pasos_base.R` | Shared code: data, second-step likelihood, marginal effects (sourced by later scripts) | — |
| `R/06_diagnostico_predictores.R` | Quick diagnostics used to select predictors | — |
| `R/07_dos_pasos.R` | Final two-step model, class profiles, blocks, marginal effects | Tables 3, A2, A4, A6 |
| `R/08_robustez_pais.R` | Full model by country | Figure 7, Table A5 |
| `R/09_noubica_sin_interes.R` | Non-placement with and without interest (H4) | Table A8 |
| `R/10_resultados_inesperados.R` | Class and corruption effects as blocks are added | Table A7 |
| `R/11_figuras.R` | Figures of the article | Figures 2–7 |
| `R/12_descriptivos.R` | Descriptive statistics | Table A3 |
| `R/13_contexto_region.R` | Andes versus the rest of Latin America | Figure A1 |
| `R/14_eiu_cultura.R` | EIU political culture scores | Figure 1 |
| `R/15_contexto_paises.R` | Support and satisfaction by country and wave | Appendix, section D |
| `R/16_coeficientes.R` | Odds ratios, Wald tests and country latent class models | Tables A9–A10 |
| `R/17_estilo_respuesta.R` | Evaluations entered as categories | Table A11 |
| `R/18_bootstrap.R` | Bootstrap of both steps (200 resamples, slow) | Table A13 |
| `R/19_extremos.R` | Control for answering style | Table A12 |
| `R/20_escala_unica.R` | Single-scale (stereotype) test (slow) | Table A15 |
| `R/21_perdidos.R` | Respondents dropped for missing predictors | Table A14 |
| `R/22_ajuste.R` | Fit statistics of the full and satisfaction models | Table A9 |

`output/` holds the tables (CSV) and figures (PNG) produced by these scripts. Code comments are in Spanish.

## Software

R 4.6.1 with dplyr 1.2.1, tidyr 1.3.2, haven 2.5.5, poLCA 1.6.0.2, nnet 7.3.20, MASS 7.3.65 and ggplot2 4.0.3. Random seeds are set in the scripts.

## Licence

Code released under the MIT Licence (see `LICENSE`). The Latinobarómetro data remain subject to the Corporación Latinobarómetro's terms of use.
