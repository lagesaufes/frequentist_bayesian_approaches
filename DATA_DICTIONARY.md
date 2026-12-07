# Data dictionary

Structure of the analysis file `dados_unificados.xlsx`, which the scripts read. The individual data are not in this repository. Answers are recorded in Portuguese.
Columns `P5` to `P24` are items 5 to 24 of the questionnaire (`docs/Questionnaire_EN.pdf`).

## Sheet `Planilha1` (one row per participant)

| Column | Content | Values (English) |
|---|---|---|
| `Id` | participant number |  |
| `Local` | data collection site (not released) |  |
| `Tipo` | environmental education context | `Formal` = formal context; `Não Formal` = non-formal context |
| `Idade` | age group (item 1) | `Acima_de_46_anos` = 46 years or older; `Entre_10_a_20_anos` = 10 to 20 years; `Entre_21_a_35_anos` = 21 to 35 years; `Entre_36_a_45_anos` = 36 to 45 years |
| `Escolaridade` | education (item 2) | `Ensino_fundamental_completo` = complete elementary school; `Ensino_fundamental_incompleto` = incomplete elementary school; `Ensino_médio_completo` = complete high school; `Ensino_médio_incompleto` = incomplete high school; `Ensino_superior_completo` = complete higher education; `Ensino_superior_incompleto` = incomplete higher education |
| `Regiao` | area of residence (item 3) | `Zona_rural` = rural area; `Zona_urbana` = urban area |
| `Sexo` | sex (item 4) | `Feminino` = female; `Masculino` = male; `Outros` = other |
| `P5` | questionnaire item 5 | `2_ações` = 2 activities; `3_ações` = 3 activities; `4_ações` = 4 activities; `Acima_de_5_ações` = more than 5 activities; `Apenas_1_ação` = 1 activity; `Nenhuma_ação` = no activity |
| `P6` | questionnaire item 6 | `1_a_2_ações` = 1 to 2 activities; `3_a_4_ações` = 3 to 4 activities; `5_a_6_ações` = 5 to 6 activities; `7_a_8_ações` = 7 to 8 activities; `Acima_de_8_ações` = more than 8 activities; `Não_participei` = did not participate |
| `P7` | multiple-answer item 7; the answers are in sheet P7 |  |
| `P8` | questionnaire item 8 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P9` | questionnaire item 9 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P10` | questionnaire item 10 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P11` | questionnaire item 11 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P12` | questionnaire item 12 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P13` | questionnaire item 13 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P14` | questionnaire item 14 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P15` | questionnaire item 15 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P16` | questionnaire item 16 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P17` | questionnaire item 17 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P18` | questionnaire item 18 | `Concordo` = agree; `Concordo_totalmente` = strongly agree; `Discordo` = disagree; `Discordo_totalmente` = strongly disagree; `Não_concordo_nem_discordo` = neither agree nor disagree |
| `P19` | questionnaire item 19 | `1_pessoa` = 1 person; `2_pessoas` = 2 people; `3_pessoas` = 3 people; `4_pessoas` = 4 people; `Acima_de_5_pessoas` = more than 5 people |
| `P20` | questionnaire item 20 | `Não` = no; `Sim` = yes |
| `P21` | questionnaire item 21 | `Não` = no; `Sim` = yes |
| `P22` | questionnaire item 22 | `Frequentemente` = often; `Muito_frequentemente` = very often; `Nunca` = never; `Ocasionalmente` = occasionally; `Raramente` = rarely |
| `P23` | questionnaire item 23 | `Não` = no; `Sim` = yes |
| `P24` | questionnaire item 24 | `1_vez_por_semana` = once a week; `2_vezes_por_semana` = twice a week; `3_vezes_por_semana` = 3 times a week; `4_vezes_por_semana` = 4 times a week; `Nunca` = never; `Não_sei` = do not know (recorded in the data, not a printed option); `Raramente` = rarely |
| `Ind.secos` | site-level indicator, not used in the article |  |
| `Ind.rejeito` | site-level indicator, not used in the article |  |

## Sheet `P7` (one row per participant and activity)

Participant number, education context and site appear in the first row of each participant; the column `Ações` lists the environmental education activities reported, one per row. The analyses of Question 14 use the 190 participants with at least one activity (one participant number appears in two blocks). For one participant the context differs between the two sheets, as stated in the article.
