# =====================================================================
# 5. Tabelas, figuras (PT e EN) e números do artigo revisado (v.2)
# Não ajusta modelos: lê as saídas já salvas.
# Uso:  Rscript 5.tabelas_figuras_v2.R "<pasta v.2>" "<pasta v.1>"
# =====================================================================
suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(ggplot2)
  library(writexl)
})
args <- commandArgs(trailingOnly = TRUE)
raiz <- if (length(args)) args[1] else normalizePath("..")
v1   <- if (length(args) > 1) args[2] else file.path(raiz, "..", "v.1")
ent  <- file.path(raiz, "Saídas brutas", "resultados_integrados")
rev  <- file.path(raiz, "Saídas brutas", "revisao_v2")
sai  <- file.path(raiz, "Saidas_para_o_Artigo")
supl <- file.path(sai, "Material_Suplementar")
figd <- file.path(raiz, "Artigo", "05_Figures")
for (p in c(sai, supl, figd)) dir.create(p, showWarnings = FALSE, recursive = TRUE)

ler <- function(...) suppressMessages(read_excel(file.path(...)))
s1 <- ler(ent, "material_suplementar", "Tabela_S1_comparacao_controlada_todos_efeitos.xlsx")
s1$Q <- paste0("Q", s1$Questao)
s2 <- ler(ent, "material_suplementar", "Tabela_S2_analise_bivariada_FDR.xlsx")
s3 <- ler(ent, "material_suplementar", "Tabela_S3_sensibilidade_priors.xlsx")
banco <- ler(ent, "dados_consolidados", "banco_contrastes_v6.xlsx")
firth <- ler(rev, "auditoria_separacao_harmonizados.xlsx")
firth <- suppressMessages(read_excel(file.path(rev, "auditoria_separacao_harmonizados.xlsx"), sheet = "ML_Firth_Bayes"))
sep <- suppressMessages(read_excel(file.path(rev, "auditoria_separacao_harmonizados.xlsx"), sheet = "deteccao_separacao"))
aba <- function(arq, s) suppressMessages(read_excel(file.path(rev, arq), sheet = s))
loc_f <- aba("sensibilidade_local_coleta.xlsx", "efeitos_com_local")
loc_m <- aba("sensibilidade_local_coleta.xlsx", "modelos_com_local")
loo   <- aba("sensibilidade_local_coleta.xlsx", "um_local_por_vez")
loc_b <- aba("sensibilidade_local_bayes.xlsx", "efeitos")
diag_b <- aba("sensibilidade_local_bayes.xlsx", "diagnosticos")
q14f <- aba("sensibilidade_local_bayes.xlsx", "Q14_frequentista")
# o writexl grava "Inf" como texto; devolve essas colunas a número
loc_f$IC_sup <- as.numeric(loc_f$IC_sup)
q14f$IC0_sup <- as.numeric(q14f$IC0_sup); q14f$IC1_sup <- as.numeric(q14f$IC1_sup)
d <- as.data.frame(ler(raiz, "Script", "dados", "dados_unificados.xlsx"))

# ---------------------------------------------------------------------
# Rótulos
# ---------------------------------------------------------------------
questoes <- tibble::tribble(
  ~Q, ~item, ~pt, ~en, ~tipo, ~pred, ~anal,
  "Q1","8","Conhecimento do destino dos resíduos","Awareness of waste destination","bin","A","M",
  "Q2","9","Existência de abastecimento de água e esgoto","Public water supply and sewerage","bin","A","M",
  "Q3","10","Eficiência da coleta de esgoto","Efficiency of sewage collection","bin","A","M",
  "Q4","11","Lançamento de esgoto em corpos d'água","Sewage discharge into water bodies","bin","A","M",
  "Q5","12","Confiança na qualidade da água consumida","Confidence in drinking water quality","bin","A","M",
  "Q6","13","Importância dos catadores","Importance of waste pickers","bin","A","M",
  "Q7","14","Descarte de resíduos em espaços públicos","Waste dumping in public spaces","bin","A","M",
  "Q8","15","Ações dos moradores para preservar áreas","Residents' actions to preserve areas","bin","A","M",
  "Q9","16","Valorização e uso das áreas naturais","Valuing and use of natural areas","bin","A","M",
  "Q10","17","Responsabilidade pelos próprios resíduos","Responsibility for household waste","bin","B","M",
  "Q11","22","Frequência de separação de recicláveis","Frequency of separating recyclables","ord","C","O",
  "Q12","22","Separação de recicláveis por contexto de EA","Separation of recyclables by EE context","ord","D","O1",
  "Q13","23","Coleta seletiva na comunidade","Selective collection in the community","bin","E","U",
  "Q14","7","Modalidades de EA por contexto","EE activity types by context","mult","D","U",
  "Q15","20","Lixeiras para recicláveis no domicílio","Recycling bins in the household","bin","F","M")
pred_txt <- list(
  pt = c(A = "Idade, escolaridade, área de residência, sexo, ações em 12 meses, ações em 5 anos",
         B = "Idade, escolaridade, área de residência, sexo, opinião sobre catadores",
         C = "Idade, escolaridade, área de residência, sexo, ações em 12 meses, ações em 5 anos, opinião sobre catadores",
         D = "Contexto de EA (formal ou não formal)", E = "Área de residência",
         F = "Número de moradores, espaço para separar resíduos"),
  en = c(A = "Age, education, area of residence, sex, activities in 12 months, activities in 5 years",
         B = "Age, education, area of residence, sex, view on waste pickers",
         C = "Age, education, area of residence, sex, activities in 12 months, activities in 5 years, view on waste pickers",
         D = "EE context (formal or non-formal)", E = "Area of residence",
         F = "Household size, space to separate waste"))
tipo_txt <- list(pt = c(bin = "Binário", ord = "Ordinal (5 níveis)", mult = "Binário por modalidade"),
                 en = c(bin = "Binary", ord = "Ordinal (5 levels)", mult = "Binary, one per activity type"))
anal_txt <- list(
  pt = c(M = "Bivariada; regressão logística múltipla (frequentista e Bayesiana); Firth; local",
         O = "Bivariada; regressão ordinal múltipla (frequentista e Bayesiana); exploratória",
         O1 = "Bivariada; modelo ordinal Bayesiano; exploratória",
         U = "Bivariada; regressão logística Bayesiana com um preditor; local"),
  en = c(M = "Bivariate; multiple logistic regression (frequentist and Bayesian); Firth; site",
         O = "Bivariate; multiple ordinal regression (frequentist and Bayesian); exploratory",
         O1 = "Bivariate; Bayesian ordinal model; exploratory",
         U = "Bivariate; single-predictor Bayesian logistic regression; site"))
termos <- tibble::tribble(
  ~Efeito_freq, ~tpt, ~ten,
  "EscolaridadeEnsino_médio", "Ensino médio vs. fundamental", "High school vs. elementary",
  "EscolaridadeEnsino_superior", "Ensino superior vs. fundamental", "Higher vs. elementary",
  "RegiaoZona_rural", "Área rural vs. urbana", "Rural vs. urban area",
  "IdadeAcima_de_20_anos", "Mais de 20 anos vs. até 20", "Over 20 vs. 20 or younger",
  "SexoFeminino", "Feminino vs. masculino", "Female vs. male",
  "SexoOutros", "Outros vs. masculino", "Other vs. male",
  "P5Apenas_1_ação", "1 ação em 12 meses vs. nenhuma", "1 activity in 12 months vs. none",
  "P52_ações", "2 ações em 12 meses vs. nenhuma", "2 activities in 12 months vs. none",
  "P53_ações", "3 ações em 12 meses vs. nenhuma", "3 activities in 12 months vs. none",
  "P54_ações", "4 ações em 12 meses vs. nenhuma", "4 activities in 12 months vs. none",
  "P5Acima_de_5_ações", "Mais de 5 ações em 12 meses vs. nenhuma", "Over 5 activities in 12 months vs. none",
  "P61_a_2_ações", "1-2 ações em 5 anos vs. nenhuma", "1-2 activities in 5 years vs. none",
  "P63_a_4_ações", "3-4 ações em 5 anos vs. nenhuma", "3-4 activities in 5 years vs. none",
  "P65_a_6_ações", "5-6 ações em 5 anos vs. nenhuma", "5-6 activities in 5 years vs. none",
  "P67_a_8_ações", "7-8 ações em 5 anos vs. nenhuma", "7-8 activities in 5 years vs. none",
  "P6Acima_de_8_ações", "Mais de 8 ações em 5 anos vs. nenhuma", "Over 8 activities in 5 years vs. none",
  "P13Concordo", "Concorda que catadores são importantes", "Agrees waste pickers matter",
  "P192_pessoas", "2 moradores vs. 1", "2 residents vs. 1",
  "P193_pessoas", "3 moradores vs. 1", "3 residents vs. 1",
  "P194_pessoas", "4 moradores vs. 1", "4 residents vs. 1",
  "P19Acima_de_5_pessoas", "Mais de 5 moradores vs. 1", "Over 5 residents vs. 1",
  "P21Sim", "Há espaço para separar resíduos", "Space available to separate waste")
modal <- c(
  "Palestras_de_EA" = "Palestras|Lectures", "Teatro_de_EA" = "Teatro|Theater",
  "Feira_de_EA" = "Feira|Fair", "Mutirão_de_coleta_de_resíduos" = "Mutirão de coleta de resíduos|Waste clean-up drive",
  "Reuniões_comunitárias_de_EA" = "Reuniões comunitárias|Community meetings",
  "Caminhadas_ecológicas" = "Caminhadas ecológicas|Ecological walks",
  "Visitas_em_Parques_Naturais_ou_Unidades_de_Conservação" = "Visitas a parques ou unidades de conservação|Visits to parks or conservation units",
  "Campanhas_de_Coleta_Seletiva" = "Campanhas de coleta seletiva|Selective collection campaigns",
  "Campanhas_ambientais" = "Campanhas ambientais|Environmental campaigns")
nome_mod <- function(x, i) {
  k <- sub("^Q14\\|", "", x)
  v <- modal[k]
  ifelse(is.na(v), ifelse(grepl("panflet", k, ignore.case = TRUE),
                          c("Abordagem educativa (panfletagem)", "Educational leafleting")[i],
                          gsub("_", " ", k)),
         vapply(strsplit(ifelse(is.na(v), "|", v), "\\|"), `[`, "", i))
}

num <- list()   # números citados no texto

# ---------------------------------------------------------------------
# Conjunto principal (16 contrastes) com os quatro estimadores
# ---------------------------------------------------------------------
nuc <- s1 %>% filter(p_freq < 0.05, Pd >= 0.975, Q != "Q11") %>%
  transmute(Q, Efeito_freq, OR_ml = OR_freq, ml_inf = IC_freq_inf, ml_sup = IC_freq_sup, p_ml = p_freq,
            OR_b = OR_bayes, b_inf = ETI_bayes_inf, b_sup = ETI_bayes_sup, Pd_b = Pd) %>%
  left_join(loc_f %>% transmute(Q, Efeito_freq, OR_mll = OR_com_local, mll_inf = IC_inf, mll_sup = IC_sup),
            by = c("Q", "Efeito_freq")) %>%
  left_join(loc_b %>% filter(escala_sd == 2.5) %>%
              transmute(Q = modelo, Efeito_freq, OR_bl = OR, bl_inf = ETI_inf, bl_sup = ETI_sup, Pd_bl = Pd),
            by = c("Q", "Efeito_freq")) %>%
  left_join(loc_b %>% filter(escala_sd == 1) %>%
              transmute(Q = modelo, Efeito_freq, OR_bl1 = OR, Pd_bl1 = Pd),
            by = c("Q", "Efeito_freq")) %>%
  left_join(termos, by = "Efeito_freq") %>%
  mutate(ordem = as.integer(sub("Q", "", Q)),
         mantido_ml_local = (OR_mll > 1) == (OR_ml > 1) & (mll_inf > 1 | mll_sup < 1),
         mantido_b_local = (OR_bl > 1) == (OR_b > 1) & Pd_bl >= 0.975,
         grupo = case_when(grepl("^Regiao", Efeito_freq) ~ "area", grepl("^Escol", Efeito_freq) ~ "esc",
                           grepl("^Idade", Efeito_freq) ~ "idade", TRUE ~ "acoes")) %>%
  arrange(ordem, factor(grupo, c("esc", "idade", "area", "acoes")))
stopifnot(nrow(nuc) == 16, !anyNA(nuc$OR_mll), !anyNA(nuc$OR_bl), !anyNA(nuc$tpt))

num$nucleo <- nrow(nuc)
num$nucleo_por_grupo <- as.list(table(nuc$grupo))
num$mantido_ml_local <- sum(nuc$mantido_ml_local)
num$mantido_b_local <- sum(nuc$mantido_b_local)
num$mantido_ambos_local <- sum(nuc$mantido_ml_local & nuc$mantido_b_local)
num$mantidos_ml <- paste(nuc$Q, nuc$tpt)[nuc$mantido_ml_local]
num$mantidos_b <- paste(nuc$Q, nuc$tpt)[nuc$mantido_b_local]
num$area_mantido_ml <- sum(nuc$mantido_ml_local & nuc$grupo == "area")
num$area_mantido_b <- sum(nuc$mantido_b_local & nuc$grupo == "area")
num$mesma_direcao_local_ml <- sum((nuc$OR_mll > 1) == (nuc$OR_ml > 1))
num$mesma_direcao_local_b <- sum((nuc$OR_bl > 1) == (nuc$OR_b > 1))
# o núcleo coincide com o obtido pelo modelo com seleção stepwise + Bayesiano?
step <- banco %>% filter(Evidencia_freq_sub == 1, Evidencia_bayes_operacional == 1, Questao != 11)
num$nucleo_stepwise <- nrow(step)
num$nucleo_stepwise_igual <- setequal(paste0("Q", step$Questao, step$Efeito_chave),
                                      paste0(nuc$Q, s1$Efeito_chave[match(paste(nuc$Q, nuc$Efeito_freq), paste(s1$Q, s1$Efeito_freq))]))

# ---------------------------------------------------------------------
# Amostra, bivariada, concordância, priors, separação, local, Q13/Q14
# ---------------------------------------------------------------------
am <- d %>% transmute(
  Idade = ifelse(Idade == "Entre_10_a_20_anos", "ate20", "mais20"),
  Escolaridade = ifelse(grepl("fundamental", Escolaridade), "fund", ifelse(grepl("médio", Escolaridade), "medio", "sup")),
  Area = ifelse(Regiao == "Zona_urbana", "urb", "rur"),
  Sexo = c(Feminino = "fem", Masculino = "masc", Outros = "out")[Sexo],
  Contexto = ifelse(Tipo == "Formal", "formal", "naoformal"))
linhas <- tibble::tribble(
  ~var, ~cat, ~vpt, ~cpt, ~ven, ~cen,
  "Contexto","formal","Contexto de EA","Formal","EE context","Formal",
  "Contexto","naoformal","Contexto de EA","Não formal","EE context","Non-formal",
  "Idade","ate20","Idade","Até 20 anos","Age","20 years or younger",
  "Idade","mais20","Idade","Mais de 20 anos","Age","Over 20 years",
  "Escolaridade","fund","Escolaridade","Ensino fundamental","Education","Elementary",
  "Escolaridade","medio","Escolaridade","Ensino médio","Education","High school",
  "Escolaridade","sup","Escolaridade","Ensino superior","Education","Higher education",
  "Area","urb","Área de residência","Urbana","Area of residence","Urban",
  "Area","rur","Área de residência","Rural","Area of residence","Rural",
  "Sexo","fem","Sexo","Feminino","Sex","Female",
  "Sexo","masc","Sexo","Masculino","Sex","Male",
  "Sexo","out","Sexo","Outro","Sex","Other")
linhas$n <- mapply(function(v, k) sum(am[[v]] == k), linhas$var, linhas$cat)
linhas$pct <- 100 * linhas$n / nrow(d)
num$n <- nrow(d); num$amostra <- setNames(as.list(linhas$n), paste(linhas$var, linhas$cat, sep = "_"))
num$n_locais <- length(unique(d$Local))
tl <- d %>% count(Local); num$local_n_min <- min(tl$n); num$local_n_max <- max(tl$n)
por_area <- d %>% group_by(Local) %>% summarise(rur = mean(Regiao == "Zona_rural"), .groups = "drop")
num$locais_so_urbanos <- sum(por_area$rur == 0); num$locais_so_rurais <- sum(por_area$rur == 1)
num$locais_mistos <- sum(por_area$rur > 0 & por_area$rur < 1)
med <- d %>% filter(grepl("médio", Escolaridade)) %>% count(Local)
num$medio_total <- sum(med$n); num$medio_maior_local <- max(med$n)

num$biv_testes <- nrow(s2)
num$biv_fdr <- sum(s2$Evidencia_FDR_questao == 1)
num$biv_fdr_global <- sum(s2$Evidencia_FDR_global == 1)
num$biv_fdr_por_preditor <- as.list(table(s2$Preditor[s2$Evidencia_FDR_questao == 1]))

cls <- s1$Classificacao_agreement
num$contrastes <- nrow(s1)
num$mesma_direcao <- sum(s1$Mesma_direcao == 1)
num$contracao <- sum(s1$Contracao_em_direcao_zero == 1)
num$conc_pos <- sum(cls == "Concordância positiva"); num$conc_neg <- sum(cls == "Concordância negativa")
num$disc_evid <- sum(cls == "Discordância de evidência"); num$disc_dir <- sum(cls == "Discordância de direção")
num$mediana_abs_delta <- median(s1$Diferenca_abs_beta)
ccc <- function(x, y) 2 * cov(x, y) / (var(x) + var(y) + (mean(x) - mean(y))^2)
est <- abs(s1$Beta_freq) <= 10
num$ccc_todos <- ccc(s1$Beta_freq, s1$Beta_bayes)
num$ccc_sens <- ccc(s1$Beta_freq[est], s1$Beta_bayes[est]); num$n_sens <- sum(est)
num$spearman_sens <- cor(s1$Beta_freq[est], s1$Beta_bayes[est], method = "spearman")
disc <- s1 %>% filter(Classificacao_agreement == "Discordância de evidência")
reverte <- function(padrao) {
  p <- s3 %>% filter(grepl(padrao, Prior))
  sum(vapply(seq_len(nrow(disc)), function(i) {
    v <- p$Pd_prior[p$Questao == disc$Questao[i] & p$Efeito == disc$Efeito_freq[i]]
    stopifnot(length(v) == 1); v >= 0.975 }, logical(1)))
}
num$priors_niveis <- unique(s3$Prior)
num$disc_revertem_normal25 <- reverte("Normal\\(0, ?2")
num$disc_revertem_cauchy <- reverte("Cauchy")
sp <- s3 %>% group_by(Questao, Efeito) %>%
  summarise(dir = n_distinct(Direcao_prior), razao = max(OR_mediana) / min(OR_mediana), .groups = "drop")
num$priors_efeitos <- nrow(sp); num$priors_dir_estavel <- sum(sp$dir == 1)
num$priors_magnitude <- sum(sp$dir == 1 & sp$razao > 2); num$priors_estaveis <- sum(sp$dir == 1 & sp$razao <= 2)
num$priors_sensiveis <- sum(sp$dir > 1)
nk <- paste(sub("Q", "", nuc$Q), nuc$Efeito_freq)
num$priors_nucleo_dir <- sum(sp$dir[paste(sp$Questao, sp$Efeito) %in% nk] == 1)
num$priors_nucleo_pd_n25 <- sum(s3$Pd_prior[grepl("Normal\\(0, ?2", s3$Prior) & paste(s3$Questao, s3$Efeito) %in% nk] >= 0.975)

num$firth_contrastes <- nrow(firth); num$firth_mesma_direcao <- sum(firth$mesma_direcao_ML_Firth)
num$firth_nucleo_mantido <- sum(firth$nucleo & firth$evid_Firth)
num$modelos_com_separacao <- sep$Q[sep$separacao_detectada]
num$epv_min <- min(sep$eventos_minoritarios_por_parametro); num$epv_max <- max(sep$eventos_minoritarios_por_parametro)
nl <- loc_m %>% filter(Q %in% c("Q1","Q2","Q4","Q5","Q6","Q7","Q8","Q9","Q10"))
num$icc_min <- min(nl$ICC); num$icc_max <- max(nl$ICC); num$icc_mediana <- median(nl$ICC)
num$icc <- setNames(as.list(loc_m$ICC), loc_m$Q)
num$loo <- loo %>% filter(paste(Q, Efeito_freq) %in% c(paste(nuc$Q, nuc$Efeito_freq), "Q13 RegiaoZona_rural"))
num$diag_local <- list(rhat_max = max(diag_b$rhat_max), neff_min = min(diag_b$neff_min),
                       divergencias = sum(diag_b$divergencias), modelos = nrow(diag_b))

# diagnósticos MCMC dos modelos principais (arquivos da v.1)
arqs <- list.files(file.path(v1, "Saídas brutas"), pattern = "^diagnosticos_MCMC.*\\.xlsx$", recursive = TRUE, full.names = TRUE)
dg <- lapply(arqs, function(a) {
  x <- suppressMessages(read_excel(a)); n <- tolower(names(x))
  if (!all(c("rhat", "ess_bulk", "ess_tail") %in% n)) return(NULL)
  names(x) <- n
  data.frame(arq = basename(a), rhat = max(x$rhat, na.rm = TRUE), bulk = min(x$ess_bulk, na.rm = TRUE), tail = min(x$ess_tail, na.rm = TRUE))
})
dg <- bind_rows(dg)
num$diag_principal <- list(arquivos = nrow(dg), rhat_max = max(dg$rhat), rhat_min_dos_maximos = min(dg$rhat),
                           bulk_min = min(dg$bulk), tail_min = min(dg$tail))

q13 <- list(ml = banco %>% filter(Questao == 13) %>% select(any_of(c("OR_bayes","ETI_bayes_inf","ETI_bayes_sup","Pd","p_BH_questao"))),
            freq_local = loc_f %>% filter(Q == "Q13"), bayes_local = loc_b %>% filter(modelo == "Q13"))
q14 <- banco %>% filter(Questao == 14) %>% select(Efeito_chave, Contraste_bayes, Efeito_bayes, OR_bayes, ETI_bayes_inf, ETI_bayes_sup, Pd, p_BH_questao, Contraste)
num$q13 <- q13
num$q14_banco <- q14
num$q14_local <- loc_b %>% filter(grepl("^Q14", modelo), escala_sd == 2.5)
num$q14_freq <- q14f
q15 <- s1 %>% filter(Q == "Q15", Efeito_freq == "P21Sim") %>%
  select(OR_freq, IC_freq_inf, IC_freq_sup, p_freq, OR_bayes, ETI_bayes_inf, ETI_bayes_sup, Pd)
num$q15 <- q15

jsonlite::write_json(num, file.path(rev, "numeros_artigo.json"), auto_unbox = TRUE, digits = 8, pretty = TRUE)

# ---------------------------------------------------------------------
# Dados das tabelas (texto já formatado, PT e EN)
# ---------------------------------------------------------------------
fmt <- function(x, k = 2, lang = "pt") {
  s <- ifelse(is.na(x), "-", ifelse(x >= 1000, formatC(x, format = "f", digits = 0),
        ifelse(x < 0.005 & x > 0, "<0.01", formatC(x, format = "f", digits = k))))
  if (lang == "pt") s <- gsub(".", ",", s, fixed = TRUE)
  s
}
ic <- function(o, i, s, lang) paste0(fmt(o, 2, lang), " (", fmt(i, 2, lang), if (lang == "pt") "–" else "–", fmt(s, 2, lang), ")")
pdf_ <- function(p, lang) paste0(fmt(100 * p, 1, lang), "%")

tab <- list()
for (L in c("pt", "en")) {
  i <- if (L == "pt") 1 else 2
  t1 <- data.frame(questoes$Q, questoes$item, questoes[[L]], tipo_txt[[L]][questoes$tipo],
                   pred_txt[[L]][questoes$pred], anal_txt[[L]][questoes$anal])
  names(t1) <- if (L == "pt") c("Questão", "Item", "Desfecho", "Tipo", "Preditores", "Análises") else
    c("Question", "Item", "Outcome", "Type", "Predictors", "Analyses")
  t2 <- data.frame(linhas[[if (L == "pt") "vpt" else "ven"]], linhas[[if (L == "pt") "cpt" else "cen"]],
                   linhas$n, fmt(linhas$pct, 1, L))
  names(t2) <- if (L == "pt") c("Característica", "Categoria", "n", "%") else c("Characteristic", "Category", "n", "%")
  oc <- questoes[[L]][match(nuc$Q, questoes$Q)]
  t3 <- data.frame(paste0(oc, " (", nuc$Q, ")"), nuc[[if (L == "pt") "tpt" else "ten"]],
                   ic(nuc$OR_ml, nuc$ml_inf, nuc$ml_sup, L),
                   paste0(ic(nuc$OR_b, nuc$b_inf, nuc$b_sup, L), "; ", pdf_(nuc$Pd_b, L)),
                   ic(nuc$OR_mll, nuc$mll_inf, nuc$mll_sup, L),
                   paste0(ic(nuc$OR_bl, nuc$bl_inf, nuc$bl_sup, L), "; ", pdf_(nuc$Pd_bl, L)))
  names(t3) <- if (L == "pt") c("Desfecho", "Contraste", "aOR frequentista (IC95%)", "OR Bayesiana (ICr95%); Pd",
                                "aOR com local (IC95%)", "OR Bayesiana com local (ICr95%); Pd") else
    c("Outcome", "Contrast", "Frequentist aOR (95% CI)", "Bayesian OR (95% CrI); Pd",
      "Site-adjusted aOR (95% CI)", "Site-adjusted Bayesian OR (95% CrI); Pd")
  tab[[paste0("t1_", L)]] <- t1; tab[[paste0("t2_", L)]] <- t2; tab[[paste0("t3_", L)]] <- t3

  # Tabela 4: questões de um preditor (Q13 e modalidades da Q14)
  mods <- loc_b %>% filter(grepl("^Q14", modelo), escala_sd == 2.5)
  chave <- function(x) tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", gsub("[^[:alnum:]]", "", x)))
  b14 <- q14
  b14$k <- chave(ifelse(is.na(b14$Contraste), b14$Efeito_chave, b14$Efeito_chave))
  mk <- chave(sub("^Q14\\|", "", mods$modelo))
  idx <- vapply(mk, function(k) { h <- which(vapply(b14$k, function(z) grepl(k, z, fixed = TRUE), logical(1)))
                                  if (length(h)) h[1] else NA_integer_ }, integer(1))
  f14 <- q14f[match(mods$modelo, q14f$modelo), ]
  sel <- which(!is.na(idx) & b14$p_BH_questao[idx] < 0.05)
  l13 <- c(
    paste0(questoes[[L]][13], " (Q13)"), if (L == "pt") "Área rural vs. urbana" else "Rural vs. urban area",
    paste0(ic(q13$ml$OR_bayes[1], q13$ml$ETI_bayes_inf[1], q13$ml$ETI_bayes_sup[1], L), "; ", pdf_(q13$ml$Pd[1], L)),
    ic(q13$freq_local$OR_com_local[1], q13$freq_local$IC_inf[1], q13$freq_local$IC_sup[1], L),
    paste0(ic(q13$bayes_local$OR[q13$bayes_local$escala_sd == 2.5], q13$bayes_local$ETI_inf[q13$bayes_local$escala_sd == 2.5],
              q13$bayes_local$ETI_sup[q13$bayes_local$escala_sd == 2.5], L), "; ",
           pdf_(q13$bayes_local$Pd[q13$bayes_local$escala_sd == 2.5], L)))
  l14 <- lapply(sel, function(j) c(
    paste0(nome_mod(mods$modelo[j], i), " (Q14)"), if (L == "pt") "Formal vs. não formal" else "Formal vs. non-formal",
    paste0(ic(b14$OR_bayes[idx[j]], b14$ETI_bayes_inf[idx[j]], b14$ETI_bayes_sup[idx[j]], L), "; ", pdf_(b14$Pd[idx[j]], L)),
    ic(f14$OR_com_local[j], f14$IC1_inf[j], f14$IC1_sup[j], L),
    paste0(ic(mods$OR[j], mods$ETI_inf[j], mods$ETI_sup[j], L), "; ", pdf_(mods$Pd[j], L))))
  t4 <- as.data.frame(do.call(rbind, c(list(l13), l14)))
  rownames(t4) <- NULL
  names(t4) <- if (L == "pt") c("Desfecho", "Contraste", "OR Bayesiana (ICr95%); Pd", "OR com local (IC95%)", "OR Bayesiana com local (ICr95%); Pd") else
    c("Outcome", "Contrast", "Bayesian OR (95% CrI); Pd", "Site-adjusted OR (95% CI)", "Site-adjusted Bayesian OR (95% CrI); Pd")
  tab[[paste0("t4_", L)]] <- t4
}
for (k in names(tab)) write_xlsx(tab[[k]], file.path(sai, paste0("Tabela_", sub("^t", "", k), ".xlsx")))
jsonlite::write_json(tab, file.path(rev, "tabelas_artigo.json"), dataframe = "values", auto_unbox = FALSE, pretty = TRUE)
jsonlite::write_json(lapply(tab, names), file.path(rev, "tabelas_cabecalhos.json"), auto_unbox = FALSE)

# ---------------------------------------------------------------------
# Figuras
# ---------------------------------------------------------------------
salvar <- function(g, nome, L, w, h) {
  base <- file.path(if (L == "en") figd else sai, nome)
  ggsave(paste0(base, ".png"), g, width = w, height = h, units = "in", dpi = 600, bg = "white")
  ggsave(paste0(base, ".pdf"), g, width = w, height = h, units = "in", device = cairo_pdf)
}
tema <- theme_minimal(base_size = 9, base_family = "sans") +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom", legend.title = element_blank(),
        plot.title = element_blank(), axis.text = element_text(colour = "black"))
metodos <- list(pt = c("Frequentista", "Bayesiano", "Frequentista com local", "Bayesiano com local"),
                en = c("Frequentist", "Bayesian", "Frequentist, site-adjusted", "Bayesian, site-adjusted"))
cores <- c("#0072B2", "#D55E00", "#56B4E9", "#E69F00"); formas <- c(16, 17, 1, 2)

for (L in c("pt", "en")) {
  curto <- nuc[[if (L == "pt") "tpt" else "ten"]]
  rot <- paste0(nuc$Q, " ", questoes[[L]][match(nuc$Q, questoes$Q)], "\n", curto)
  long <- bind_rows(
    data.frame(i = seq_len(16), m = 1, o = nuc$OR_ml, lo = nuc$ml_inf, hi = nuc$ml_sup),
    data.frame(i = seq_len(16), m = 2, o = nuc$OR_b, lo = nuc$b_inf, hi = nuc$b_sup),
    data.frame(i = seq_len(16), m = 3, o = nuc$OR_mll, lo = nuc$mll_inf, hi = nuc$mll_sup),
    data.frame(i = seq_len(16), m = 4, o = nuc$OR_bl, lo = nuc$bl_inf, hi = nuc$bl_sup))
  lim <- c(0.01, 100)
  long <- long %>% mutate(y = 17 - i + c(0.27, 0.09, -0.09, -0.27)[m],
                          metodo = factor(metodos[[L]][m], metodos[[L]]),
                          lo_c = pmax(lo, lim[1]), hi_c = pmin(hi, lim[2]),
                          o_c = pmin(pmax(o, lim[1]), lim[2]))
  seta <- grid::arrow(length = grid::unit(0.05, "in"), type = "closed")
  g1 <- ggplot(long, aes(colour = metodo, shape = metodo)) +
    geom_vline(xintercept = 1, linetype = 2, colour = "grey40") +
    geom_hline(yintercept = seq(1.5, 15.5), colour = "grey90", linewidth = 0.3) +
    geom_segment(aes(x = lo_c, xend = hi_c, y = y, yend = y), linewidth = 0.45) +
    geom_segment(data = filter(long, hi > lim[2]), aes(x = o_c, xend = hi_c, y = y, yend = y), arrow = seta, linewidth = 0.45, show.legend = FALSE) +
    geom_segment(data = filter(long, lo < lim[1]), aes(x = o_c, xend = lo_c, y = y, yend = y), arrow = seta, linewidth = 0.45, show.legend = FALSE) +
    geom_point(aes(x = o_c, y = y), size = 1.5, stroke = 0.6) +
    scale_x_log10(breaks = c(0.01, 0.1, 0.5, 1, 2, 10, 100),
                  labels = if (L == "pt") c("0,01", "0,1", "0,5", "1", "2", "10", "100") else c("0.01", "0.1", "0.5", "1", "2", "10", "100")) +
    scale_y_continuous(breaks = 16:1, labels = rot, expand = expansion(add = 0.5)) +
    coord_cartesian(xlim = lim) +
    scale_colour_manual(values = cores) + scale_shape_manual(values = formas) +
    labs(x = if (L == "pt") "Odds ratio (escala logarítmica)" else "Odds ratio (log scale)", y = NULL) +
    guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
    tema + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7.5))
  salvar(g1, "Fig1", L, 6.85, 8.6)

  # Fig 2: percentual por local (anonimizado), agrupado por área
  # códigos anônimos: sorteados uma única vez dentro de cada grupo (sem relação com o nome)
  # e guardados em chave privada, que não é publicada
  ordem_loc <- por_area %>% mutate(g = ifelse(rur == 0, 1, ifelse(rur < 1, 2, 3)))
  arq_chave <- file.path(rev, "chave_locais_NAO_PUBLICAR.xlsx")
  if (!file.exists(arq_chave)) {
    set.seed(NULL)
    sorteio <- ordem_loc[order(ordem_loc$g, runif(nrow(ordem_loc))), ]
    write_xlsx(data.frame(num = seq_len(nrow(sorteio)), Local = sorteio$Local), arq_chave)
  }
  chave <- suppressMessages(read_excel(arq_chave))
  ordem_loc$num <- chave$num[match(ordem_loc$Local, chave$Local)]
  ordem_loc <- ordem_loc[order(ordem_loc$num), ]
  stopifnot(!anyNA(ordem_loc$num), !anyDuplicated(ordem_loc$num), !is.unsorted(ordem_loc$g))
  ordem_loc$cod <- paste0(if (L == "pt") "L" else "S", ordem_loc$num)
  grupo_nome <- if (L == "pt") c("Só urbanos", "Mistos", "Só rurais") else c("Urban only", "Mixed", "Rural only")
  it <- c(Q1="P8",Q2="P9",Q3="P10",Q4="P11",Q5="P12",Q6="P13",Q7="P14",Q8="P15",Q9="P16",Q10="P17",Q13="P23")
  hm <- bind_rows(lapply(names(it), function(q) {
    ev <- if (q == "Q13") d$P23 == "Sim" else d[[it[q]]] %in% c("Concordo", "Concordo_totalmente")
    data.frame(Local = d$Local, ev = ev) %>% group_by(Local) %>% summarise(p = 100 * mean(ev), .groups = "drop") %>% mutate(Q = q)
  })) %>% left_join(ordem_loc, by = "Local") %>% left_join(tl, by = "Local") %>%
    mutate(col = factor(paste0(cod, "\nn=", n), levels = unique(paste0(ordem_loc$cod, "\nn=", tl$n[match(ordem_loc$Local, tl$Local)]))),
           grupo = factor(grupo_nome[g], grupo_nome),
           lin = factor(paste0(Q, " ", questoes[[L]][match(Q, questoes$Q)]),
                        levels = rev(paste0(names(it), " ", questoes[[L]][match(names(it), questoes$Q)]))))
  g2 <- ggplot(hm, aes(col, lin, fill = p)) + geom_tile(colour = "white") +
    geom_text(aes(label = sprintf("%.0f", p), colour = p > 55), size = 2.4, show.legend = FALSE) +
    scale_colour_manual(values = c("black", "white")) +
    scale_fill_gradient(low = "#F7FBFF", high = "#08306B", limits = c(0, 100),
                        name = if (L == "pt") "% de concordância (Q13: % sim)" else "% agreeing (Q13: % yes)") +
    facet_grid(. ~ grupo, scales = "free_x", space = "free_x") + labs(x = NULL, y = NULL) +
    tema + theme(panel.grid = element_blank(), legend.title = element_text(), legend.position = "bottom")
  salvar(g2, "Fig2", L, 6.85, 4.4)

  # Fig 3: concordância de coeficientes
  s1e <- s1[est, ]
  s1e$classe <- factor(s1e$Classificacao_agreement,
                       levels = c("Concordância positiva", "Concordância negativa", "Discordância de evidência", "Discordância de direção"),
                       labels = if (L == "pt") c("Evidência nos dois", "Sem evidência nos dois", "Evidência só no frequentista", "Sinais opostos, sem evidência") else
                         c("Evidence in both", "No evidence in either", "Frequentist evidence only", "Opposite signs, no evidence"))
  g3 <- ggplot(s1e, aes(Beta_freq, Beta_bayes, colour = classe, shape = classe)) +
    geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey40") +
    geom_hline(yintercept = 0, colour = "grey80") + geom_vline(xintercept = 0, colour = "grey80") +
    geom_point(size = 1.8, alpha = 0.85) + coord_equal(xlim = c(-4, 4), ylim = c(-4, 4)) +
    scale_colour_manual(values = c("#0072B2", "grey55", "#D55E00", "#009E73")) + scale_shape_manual(values = c(16, 1, 17, 4)) +
    labs(x = if (L == "pt") "Coeficiente frequentista (log-odds)" else "Frequentist coefficient (log-odds)",
         y = if (L == "pt") "Coeficiente Bayesiano (log-odds)" else "Bayesian coefficient (log-odds)") +
    guides(colour = guide_legend(nrow = 2)) + tema
  salvar(g3, "Fig3", L, 5.2, 5.6)

  # Figura suplementar: as discordâncias de evidência
  dd <- disc %>% left_join(termos, by = "Efeito_freq") %>%
    mutate(rot = paste0("Q", Questao, " · ", if (L == "pt") tpt else ten), y = rev(row_number()))
  ld <- bind_rows(data.frame(y = dd$y + 0.15, o = dd$OR_freq, lo = dd$IC_freq_inf, hi = dd$IC_freq_sup, m = metodos[[L]][1]),
                  data.frame(y = dd$y - 0.15, o = dd$OR_bayes, lo = dd$ETI_bayes_inf, hi = dd$ETI_bayes_sup, m = metodos[[L]][2]))
  gs <- ggplot(ld, aes(colour = factor(m, metodos[[L]][1:2]), shape = factor(m, metodos[[L]][1:2]))) +
    geom_vline(xintercept = 1, linetype = 2, colour = "grey40") +
    geom_segment(aes(x = pmax(lo, 0.02), xend = pmin(hi, 200), y = y, yend = y)) + geom_point(aes(o, y)) +
    scale_x_log10() + scale_y_continuous(breaks = dd$y, labels = dd$rot) +
    scale_colour_manual(values = cores[1:2]) + scale_shape_manual(values = formas[1:2]) +
    labs(x = if (L == "pt") "Odds ratio (escala logarítmica)" else "Odds ratio (log scale)", y = NULL) + tema
  ggsave(file.path(supl, paste0("Fig_S1_discordancias_", L, ".png")), gs, width = 6.8, height = 4.6, dpi = 400, bg = "white")
}

# Tabela S1: composição de cada local, na ordem dos códigos anônimos
t_locais <- d %>% group_by(Local) %>%
  summarise(n = n(), formal = sum(Tipo == "Formal"), nformal = sum(Tipo != "Formal"),
            urb = sum(Regiao == "Zona_urbana"), rur = sum(Regiao == "Zona_rural"),
            medio = sum(grepl("médio", Escolaridade)), .groups = "drop") %>%
  mutate(num = ordem_loc$num[match(Local, ordem_loc$Local)]) %>% arrange(num) %>%
  transmute(cod = paste0("S", num), n, formal, nformal, urb, rur, medio)
stopifnot(!anyNA(t_locais$cod), sum(t_locais$n) == nrow(d))
jsonlite::write_json(t_locais, file.path(rev, "tabela_locais.json"), dataframe = "values")

# Planilha única de resultados (material suplementar; só agregados)
# nomes dos locais de coleta saem como códigos (os mesmos da Fig. 2)
loo$local_p_max <- ordem_loc$cod[match(loo$local_p_max, ordem_loc$Local)]
stopifnot(!anyNA(loo$local_p_max))
write_xlsx(list(
  S1_harmonizados_165 = s1, S2_bivariada_FDR = s2, S3_priors = s3,
  S4_ML_Firth_Bayes = firth, S4_separacao = sep,
  S5_local_frequentista = loc_f, S5_local_modelos = loc_m, S5_um_local_por_vez = loo,
  S6_local_bayes = loc_b, S6_diagnosticos = diag_b, S6_Q14_frequentista = q14f,
  S7_stepwise = banco), file.path(supl, "Online_Resource_2_Results.xlsx"))

cat("Núcleo:", num$nucleo, "| mantidos com local: freq", num$mantido_ml_local, "Bayes", num$mantido_b_local,
    "| área: freq", num$area_mantido_ml, "Bayes", num$area_mantido_b, "\n")
print(tab$t3_pt, right = FALSE)
print(tab$t4_pt, right = FALSE)
str(num[c("biv_testes","biv_fdr","contrastes","mesma_direcao","contracao","conc_pos","conc_neg","disc_evid","disc_dir",
          "disc_revertem_normal25","disc_revertem_cauchy","priors_niveis","priors_efeitos","priors_dir_estavel","priors_estaveis",
          "priors_magnitude","priors_sensiveis","priors_nucleo_dir","priors_nucleo_pd_n25","nucleo_stepwise","nucleo_stepwise_igual",
          "diag_principal","diag_local","icc_min","icc_max","icc_mediana","ccc_todos","ccc_sens","spearman_sens","mediana_abs_delta")])
cat("\nBiv FDR por preditor:\n"); print(unlist(num$biv_fdr_por_preditor))
cat("FIM\n")
