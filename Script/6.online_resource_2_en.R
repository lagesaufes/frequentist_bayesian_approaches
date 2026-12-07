# =====================================================================
# 6. Online Resource 2 em inglês (arquivo que vai para a revista)
# Lê a planilha consolidada pelo script 5 e grava a versão com rótulos
# em inglês e uma aba README. Não ajusta modelos.
# Uso:  Rscript --encoding=UTF-8 6.online_resource_2_en.R "<pasta v.2>"
# =====================================================================
suppressPackageStartupMessages({library(readxl); library(writexl); library(dplyr)})
args <- commandArgs(trailingOnly = TRUE)
raiz <- if (length(args)) args[1] else normalizePath("..")
ent <- file.path(raiz, "Saidas_para_o_Artigo", "Material_Suplementar", "Online_Resource_2_Results.xlsx")
sai <- file.path(raiz, "Artigo", "05_Supporting_Information", "Online_Resource_2_Results.xlsx")
aba <- function(s) suppressMessages(read_excel(ent, sheet = s))
chave <- function(x) {
  k <- gsub("[^a-z0-9]", "", chartr("áàâãéêíóôõúç", "aaaaeeiooouc", tolower(x)))
  # algumas saídas repetem o nome do termo duas vezes
  meio <- nchar(k) %/% 2
  ifelse(nchar(k) > 0 & nchar(k) %% 2 == 0 & substr(k, 1, meio) == substr(k, meio + 1, nchar(k)),
         substr(k, 1, meio), k)
}
traduzir <- function(x, dic, nome) {
  k <- chave(x); v <- unname(dic[k])
  falta <- unique(x[is.na(v) & !is.na(x)])
  if (length(falta)) stop("sem rótulo em ", nome, ": ", paste(falta, collapse = "; "))
  v
}

outcome <- c(Q1 = "Awareness of waste destination", Q2 = "Public water supply and sewerage",
  Q3 = "Efficiency of sewage collection", Q4 = "Sewage discharge into water bodies",
  Q5 = "Confidence in drinking water quality", Q6 = "Importance of waste pickers",
  Q7 = "Waste dumping in public spaces", Q8 = "Residents' actions to preserve areas",
  Q9 = "Valuing and use of natural areas", Q10 = "Responsibility for household waste",
  Q11 = "Frequency of separating recyclables", Q12 = "Separation of recyclables by EE context",
  Q13 = "Selective collection in the community", Q14 = "EE activity types by context",
  Q15 = "Recycling bins in the household")
ativ <- c(palestrasdeea = "EE lectures", teatrodeea = "EE theater", feiradeea = "EE fair",
  mutiraodecoletaderesiduos = "Waste clean-up drive", abordagemeducativapanfletagem = "Educational leafleting",
  reunioescomunitariasdeea = "EE community meeting", caminhadasecologicas = "Ecological walks",
  concursosdeea = "EE competitions", visitaemprojetosdeea = "Visit to environmental projects",
  campanhasdecoletaseletiva = "Selective collection campaigns",
  visitaaocmr = "Visit to the waste pickers' association",
  visitasemparquesnaturaisouunidadesdeconservacao = "Visits to parks or conservation units",
  campanhasambientais = "Environmental campaigns")
efeito <- c(
  idadeacimade20anos = "Age: over 20 vs. 20 or younger",
  escolaridadeensinomedio = "Education: high school vs. elementary",
  escolaridadeensinosuperior = "Education: higher vs. elementary",
  regiaozonarural = "Area of residence: rural vs. urban",
  sexofeminino = "Sex: female vs. male", sexooutros = "Sex: other vs. male",
  p5apenas1acao = "EE activities, 12 months: 1 vs. none", p52acoes = "EE activities, 12 months: 2 vs. none",
  p53acoes = "EE activities, 12 months: 3 vs. none", p54acoes = "EE activities, 12 months: 4 vs. none",
  p5acimade5acoes = "EE activities, 12 months: more than 5 vs. none",
  p61a2acoes = "EE activities, 5 years: 1-2 vs. none", p63a4acoes = "EE activities, 5 years: 3-4 vs. none",
  p65a6acoes = "EE activities, 5 years: 5-6 vs. none", p67a8acoes = "EE activities, 5 years: 7-8 vs. none",
  p6acimade8acoes = "EE activities, 5 years: more than 8 vs. none",
  p13concordo = "Waste pickers matter: agrees vs. does not agree",
  p192pessoas = "Household size: 2 vs. 1", p193pessoas = "Household size: 3 vs. 1",
  p194pessoas = "Household size: 4 vs. 1", p19acimade5pessoas = "Household size: more than 5 vs. 1",
  p21sim = "Space to separate waste: yes vs. no",
  tipoformal = "EE context: formal vs. non-formal", tiponaoformal = "EE context: non-formal vs. formal",
  setNames(paste("Formal vs. non-formal:", ativ), names(ativ)))
preditor <- c(idade = "Age", escolaridade = "Education", regiao = "Area of residence", sexo = "Sex",
  p5 = "EE activities in 12 months", p6 = "EE activities in 5 years", p13 = "View on waste pickers",
  tipo = "EE context", p19 = "Household size", p21 = "Space to separate waste",
  setNames(paste("EE context (activity:", paste0(ativ, ")")), names(ativ)))
teste <- c("Qui-quadrado de Pearson" = "Pearson chi-square",
           "Teste de Fisher com simulação de Monte Carlo" = "Fisher's exact test, Monte Carlo",
           "Teste exato de Fisher" = "Fisher's exact test")
acordo <- c("Concordância positiva" = "Evidence in both", "Concordância negativa" = "No evidence in either",
            "Discordância de evidência" = "Evidence in one paradigm only", "Discordância de direção" = "Opposite signs")
modelo_nome <- function(x) {
  q <- sub("\\|.*$", "", x); a <- ifelse(grepl("\\|", x), sub("^[^|]*\\|", "", x), NA)
  ifelse(is.na(a), q, paste0(q, ": ", unname(ativ[chave(a)])))
}

s1 <- aba("S1_harmonizados_165")
o1 <- s1 %>% transmute(Question = Q, Outcome = unname(outcome[Q]), Contrast = traduzir(Efeito_freq, efeito, "S1"),
  N = N_modelo, Model_formula = Formula_modelo, Frequentist_OR = OR_freq, CI95_low = IC_freq_inf,
  CI95_high = IC_freq_sup, p_value = p_freq, Bayesian_OR = OR_bayes, CrI95_low = ETI_bayes_inf,
  CrI95_high = ETI_bayes_sup, Pd = Pd, Frequentist_coefficient = Beta_freq, Bayesian_coefficient = Beta_bayes,
  Same_direction = Mesma_direcao, Shrinkage_toward_zero = Contracao_em_direcao_zero,
  Agreement = unname(acordo[Classificacao_agreement]))

s2 <- aba("S2_bivariada_FDR")
o2 <- s2 %>% transmute(Question = paste0("Q", Questao), Outcome = unname(outcome[Question]),
  Predictor = traduzir(Preditor, preditor, "S2"), N = N, Test = unname(teste[Teste]), p_value = p_value,
  q_within_question = p_BH_questao, q_global = p_BH_global, Cramers_V = Cramer_V, OR = OR,
  CI95_low = IC_inferior, CI95_high = IC_superior, q_below_0.05 = Evidencia_FDR_questao)

s3 <- aba("S3_priors")
o3 <- s3 %>% transmute(Question = paste0("Q", Questao), Outcome = unname(outcome[Question]),
  Contrast = traduzir(Efeito_chave, efeito, "S3"), Prior = Prior, Bayesian_OR = OR_mediana,
  P_OR_above_1 = P_OR_maior_1, P_OR_below_1 = P_OR_menor_1, Pd = Pd_prior)

s4 <- aba("S4_ML_Firth_Bayes")
o4 <- s4 %>% transmute(Question = Q, Outcome = unname(outcome[Q]), Contrast = traduzir(Efeito_freq, efeito, "S4"),
  ML_OR = OR_freq, ML_CI95_low = IC_freq_inf, ML_CI95_high = IC_freq_sup, ML_p = p_freq,
  Firth_OR = OR_firth, Firth_CI95_low = IC_firth_inf, Firth_CI95_high = IC_firth_sup, Firth_p = p_firth,
  Bayesian_OR = OR_bayes, CrI95_low = ETI_bayes_inf, CrI95_high = ETI_bayes_sup, Pd = Pd,
  Main_association = nucleo, Same_direction_ML_Firth = mesma_direcao_ML_Firth)

s4s <- aba("S4_separacao")
o4s <- s4s %>% transmute(Question = Q, n = n, Events = eventos, Parameters = parametros,
  Minority_events_per_parameter = eventos_minoritarios_por_parametro, Separation_detected = separacao_detectada,
  Infinite_coefficients = gsub("IdadeAcima_de_20_anos", "age over 20",
                               gsub("EscolaridadeEnsino_superior", "higher education", coeficientes_infinitos)))

s5 <- aba("S5_local_frequentista")
o5 <- s5 %>% transmute(Question = Q, Outcome = unname(outcome[Q]), Contrast = traduzir(Efeito_freq, efeito, "S5"),
  OR_without_site = OR_sem_local, OR_with_site = OR_com_local, CI95_low = IC_inf, CI95_high = IC_sup,
  Main_association = nucleo, Persisted_with_site = mantido)
s5m <- aba("S5_local_modelos")
o5m <- s5m %>% transmute(Question = Q, Outcome = unname(outcome[Q]), n = n, SD_site_intercept = dp_intercepto_local,
  ICC = ICC, Singular_fit = singular, Warnings = avisos)
s5l <- aba("S5_um_local_por_vez")
o5l <- s5l %>% transmute(Question = Q, Contrast = traduzir(Efeito_freq, efeito, "S5 loo"), OR_min = OR_min,
  OR_max = OR_max, p_max = p_max, Excluded_site_at_p_max = local_p_max, Direction_stable = direcao_estavel,
  Exclusions_with_p_above_0.05 = exclusoes_sem_evidencia)

s6 <- aba("S6_local_bayes")
o6 <- s6 %>% transmute(Model = modelo_nome(modelo), Prior_mean_site_SD = escala_sd,
  Contrast = traduzir(Efeito_freq, efeito, "S6"), Bayesian_OR = OR, CrI95_low = ETI_inf, CrI95_high = ETI_sup, Pd = Pd)
s6d <- aba("S6_diagnosticos")
o6d <- s6d %>% transmute(Model = modelo_nome(modelo), Prior_mean_site_SD = escala_sd, n = n, Rhat_max = rhat_max,
  ESS_min = neff_min, Divergent_transitions = divergencias, SD_site_intercept = dp_local)
s6q <- aba("S6_Q14_frequentista")
o6q <- s6q %>% transmute(Model = modelo_nome(modelo), OR_without_site = OR_sem_local, CI95_low_without = IC0_inf,
  CI95_high_without = IC0_sup, p_without = p_sem_local, OR_with_site = OR_com_local, CI95_low_with = IC1_inf,
  CI95_high_with = IC1_sup, SD_site_intercept = dp_local)

s7 <- aba("S7_stepwise")
o7 <- s7 %>% transmute(Question = paste0("Q", Questao), Outcome = unname(outcome[Question]),
  Contrast = traduzir(Efeito_chave, efeito, "S7"), Selected_model_OR = OR_freq_sub, CI95_low = IC_freq_sub_inf,
  CI95_high = IC_freq_sub_sup, p_value = p_freq_sub, Bayesian_OR = OR_bayes, CrI95_low = ETI_bayes_inf,
  CrI95_high = ETI_bayes_sup, Pd = Pd, Bivariate_q = p_BH_questao)

readme <- data.frame(Item = c(
  "Online Resource 2: full results", "Article", "Journal", "Authors", "Corresponding author",
  "", "S1_Contrasts", "S2_Bivariate", "S3_Priors", "S4_Firth", "S4_Separation", "S5_Site_frequentist",
  "S5_Site_models", "S5_Leave_one_site_out", "S6_Site_Bayesian", "S6_Diagnostics", "S6_Q14_frequentist",
  "S7_Variable_selection", "", "Questions and items", "Main association", "Site codes", "Very large odds ratios"),
  Description = c(
  "Aggregated results only; no individual-level data.",
  "Inferential robustness of factors associated with environmental sanitation perceptions and practices: frequentist and Bayesian estimation and the role of the data collection site",
  "Environmental Management",
  "Rodrigo Pratte Santos, Willian dos Santos Poton, Saulo Almeida Morellato, Renato Ribeiro Siman",
  "Rodrigo Pratte Santos, Federal University of Espírito Santo, Brazil",
  "",
  "165 contrasts estimated with the same specification by maximum likelihood and by Bayesian regression",
  "83 bivariate tests with Benjamini-Hochberg adjusted p values (q)",
  "Prior sensitivity: Normal(0,1), Normal(0,2.5) and Cauchy(0,2.5)",
  "Binary models: maximum likelihood, Firth-penalized and Bayesian estimates",
  "Separation check and minority events per parameter",
  "Frequentist estimates with a random intercept for collection site",
  "Site standard deviation and intraclass correlation",
  "Models refitted leaving out one collection site at a time",
  "Bayesian estimates with a random intercept for site (two priors for the site standard deviation)",
  "Convergence diagnostics of the Bayesian site models",
  "Question 14: frequentist estimates without and with site",
  "Frequentist models with variable selection (AIC), not used in the paradigm comparison",
  "",
  "Q1 to Q15 are the analytical questions of Table 1. In model formulas, Pn is item n of the questionnaire (Online Resource 1); Regiao is area of residence, Idade age, Escolaridade education, Sexo sex.",
  "Questions 1 to 10 and 15 with p < 0.05 and Pd >= 97.5%",
  "S1 to S10 are the anonymized collection sites shown in Fig. 2",
  "Values far above 100 or close to 0 reflect separation or very sparse cells and should not be interpreted"))

write_xlsx(list(README = readme, S1_Contrasts = o1, S2_Bivariate = o2, S3_Priors = o3, S4_Firth = o4,
  S4_Separation = o4s, S5_Site_frequentist = o5, S5_Site_models = o5m, S5_Leave_one_site_out = o5l,
  S6_Site_Bayesian = o6, S6_Diagnostics = o6d, S6_Q14_frequentist = o6q, S7_Variable_selection = o7), sai)
cat("gravado:", sai, "\n")
cat("linhas:", paste(sapply(list(o1, o2, o3, o4, o4s, o5, o5m, o5l, o6, o6d, o6q, o7), nrow), collapse = " "), "\n")
cat("NA em Outcome/Agreement/Test:", sum(is.na(o1$Outcome), is.na(o1$Agreement), is.na(o2$Test), is.na(o2$Outcome),
                                        is.na(o3$Outcome), is.na(o7$Outcome)), "\n")
