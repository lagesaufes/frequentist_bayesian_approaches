# Inferential robustness of factors associated with environmental sanitation perceptions and practices: frequentist and Bayesian estimation and the role of the data collection site

Code and aggregated results of the study by Rodrigo Pratte Santos, Willian dos Santos Poton, Saulo Almeida Morellato, Renato Ribeiro Siman.
Environmental Sanitation Management Laboratory (LAGESA), Federal University of Espírito Santo (UFES), Brazil.
Status: manuscript in preparation for submission.

[Resumo em português](#resumo-em-português) ao final desta página.

## About the study

Surveys of environmental sanitation perceptions and practices often recruit participants through schools and communities and examine many variables in modest samples. This study asks how robust the factors associated with these perceptions and practices are to the way they are estimated.

**Data.** A questionnaire on environmental perception, sanitation and participation in selective waste collection, answered by 193 participants from 10 sites in the state of Espírito Santo, Brazil, in formal and non-formal environmental education (EE) contexts and in urban and rural areas.

**Analysis.** Bivariate tests and sensitivity to the priors for the 15 analytical questions; frequentist and Bayesian multiple regressions with the same specification for Q1 to Q11 and Q15; Firth penalized regression for Q1 to Q10 and Q15; a random intercept for the data collection site for Q1 to Q10 and Q13 to Q15.

**Main findings** (current version of the manuscript, not yet peer reviewed):

- Across 165 comparable contrasts, the two paradigms agreed in direction in 90.9%, and 87.3% of the Bayesian estimates were smaller in magnitude.
- Sixteen associations had evidence under both paradigms, seven of them with area of residence, and all persisted in Firth regression.
- With the collection site in the model, five remained under each paradigm and four under both.
- Age and EE context coincided completely in the sample and could not be separated.
- Agreement between paradigms was not enough to indicate robustness: the data collection structure weighed more than the estimation method.

### Analytical questions

| Question | Questionnaire item | Outcome |
|---|---|---|
| Q1 | 8 | Awareness of waste destination |
| Q2 | 9 | Public water supply and sewerage |
| Q3 | 10 | Efficiency of sewage collection |
| Q4 | 11 | Sewage discharge into water bodies |
| Q5 | 12 | Confidence in drinking water quality |
| Q6 | 13 | Importance of waste pickers |
| Q7 | 14 | Waste dumping in public spaces |
| Q8 | 15 | Residents' actions to preserve areas |
| Q9 | 16 | Valuing and use of natural areas |
| Q10 | 17 | Responsibility for household waste |
| Q11 | 22 | Frequency of separating recyclables |
| Q12 | 22 | Separation of recyclables by EE context |
| Q13 | 23 | Selective collection in the community |
| Q14 | 7 | EE activity types by context |
| Q15 | 20 | Recycling bins in the household |

## Contents

| Path | Content |
|---|---|
| `Script/2.analise_v6_Pratte.qmd` | bivariate, frequentist and Bayesian analyses, harmonized comparison, prior sensitivity |
| `Script/3.sensibilidades_v2.R` | separation, Firth regression, frequentist analyses by collection site |
| `Script/4.local_bayes_v2.R` | Bayesian models with a random intercept for site (rstanarm) |
| `Script/5.tabelas_figuras_v2.R` | tables and figures of the article |
| `Script/6.online_resource_2_en.R` | assembles the results workbook |
| `results/Online_Resource_2_Results.xlsx` | aggregated results, with sites coded S1 to S10 |
| `docs/Questionnaire_EN.pdf` | questionnaire (English translation) |
| `DATA_DICTIONARY.md` | structure of the analysis file |
| `sessionInfo/` | package versions of each stage |

## Individual data

The individual answers are **not** in this repository. The sample includes minors, participants were told that their data would not be disclosed, and removing names and site identifiers was not enough to rule out re-identification. For questions about the data, contact the corresponding author named in the article.

## Running the code

The scripts document the analyses and need the analysis file, saved as `Script/dados/dados_unificados.xlsx`. Comments are in Portuguese. The sequence below follows the authors' folder layout and has not been tested end to end from a clean copy.

1. Main analyses (R 4.3.2, Stan toolchain, Quarto, LaTeX; Question 14 was run again in R 4.6.1 with brms 2.23.0 after a data-entry correction): in `Script/`, run `quarto render 2.analise_v6_Pratte.qmd`. Packages: tidyverse, readxl, openxlsx, officer, flextable, gt, gtsummary, MASS, car, GGally, nortest, lmtest, glmtoolbox, ecostats, hnp, ResourceSelection, brms, posterior, bayesplot, brant, detectseparation, logistf, scales.
2. Copy the `resultados*` folders created in `Script/` to a folder named `Saídas brutas` at the repository root.
3. From the root (R 4.6.1): `Rscript --encoding=UTF-8 Script/3.sensibilidades_v2.R .` and then `Rscript --encoding=UTF-8 Script/4.local_bayes_v2.R .` (readxl, dplyr, tidyr, writexl, logistf, detectseparation, lme4, rstanarm).
4. Create the folder `Artigo/04_Supporting_Information`, then run `Rscript --encoding=UTF-8 Script/5.tabelas_figuras_v2.R . .` and `Rscript --encoding=UTF-8 Script/6.online_resource_2_en.R .` (also ggplot2 and jsonlite). They rebuild the tables, figures and results workbook. Without the private key, script 5 draws new site codes, which will differ from those in the article.

## Ethics

The study was approved by the Research Ethics Committee of the Federal University of Espírito Santo (opinion no. 6,947,274).

## Licenses

Code (`Script/`): MIT License (`LICENSE`). Documentation and aggregated results: CC BY 4.0 (`LICENSE-DATA.txt`).

## Citation

Please cite the article (reference to be added on publication).

## Resumo em português

**O estudo.** Investiga se os fatores associados a percepções e práticas de saneamento ambiental se mantêm conforme a forma de estimação. Responderam ao questionário 193 participantes de 10 locais do Espírito Santo, em contextos formais e não formais de educação ambiental, em áreas urbanas e rurais. Há análise bivariada e sensibilidade às distribuições a priori nas 15 perguntas; regressões frequentistas e Bayesianas com a mesma especificação em Q1 a Q11 e Q15; regressão de Firth em Q1 a Q10 e Q15; e intercepto aleatório para o local de coleta em Q1 a Q10 e Q13 a Q15.

**Principal resultado** (versão atual do manuscrito, ainda sem revisão por pares): a concordância entre os dois paradigmas não bastou para indicar robustez. Das 16 associações com evidência em ambos, quatro se mantiveram nos dois quando o local de coleta entrou no modelo.

**O que há aqui.** Os scripts em R, os resultados agregados, o questionário em inglês, o dicionário de variáveis e as versões dos pacotes.

**O que não há.** As respostas individuais. A amostra inclui menores de idade, os participantes foram informados de que seus dados não seriam divulgados, e retirar nomes e identificadores de local não bastou para afastar a reidentificação.
