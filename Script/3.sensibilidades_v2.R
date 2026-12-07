# =====================================================================
# 3. Análises de sensibilidade da revisão (v.2) - dezembro de 2026
#
# Plano definido ANTES de olhar os resultados:
#  A) Separação/esparsidade nos 12 modelos frequentistas harmonizados
#     (Q1-Q11 e Q15): detector de separação, regressão de Firth nos 11
#     modelos binários e células vazias no modelo ordinal (Q11).
#  B) Local de coleta (10 locais): intercepto aleatório por local nos
#     modelos binários (Q1-Q10, Q13 e Q15) e exclusão de um local por vez
#     nos contrastes principais.
#
# Contraste principal ("núcleo"): p < 0,05 no modelo harmonizado E
# Pd >= 97,5% no modelo Bayesiano, excluída a Q11 (odds proporcionais).
# Critério de manutenção nas sensibilidades: mesma direção e IC95% sem 1.
#
# Uso:  Rscript 3.sensibilidades_v2.R "<pasta v.2>"
# =====================================================================
suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(writexl)
  library(logistf); library(detectseparation); library(lme4)
})
options(width = 160)

args <- commandArgs(trailingOnly = TRUE)
raiz <- if (length(args)) args[1] else normalizePath("..")
ent  <- file.path(raiz, "Saídas brutas", "resultados_integrados")
sai  <- file.path(raiz, "Saídas brutas", "revisao_v2")
dir.create(sai, showWarnings = FALSE, recursive = TRUE)

modelos <- readRDS(file.path(ent, "auditoria", "modelos_frequentistas_harmonizados.rds"))
s1 <- read_excel(file.path(ent, "material_suplementar",
                           "Tabela_S1_comparacao_controlada_todos_efeitos.xlsx"))
s1$Q <- paste0("Q", s1$Questao)
d <- as.data.frame(read_excel(file.path(raiz, "Script", "dados", "dados_unificados.xlsx"), sheet = 1))

# ---------------------------------------------------------------------
# 0. Conferência: recuperar o local de cada linha dos modelos salvos
# ---------------------------------------------------------------------
concorda <- c("Concordo", "Concordo_totalmente")
item <- c(Q1 = "P8", Q2 = "P9", Q3 = "P10", Q4 = "P11", Q5 = "P12", Q6 = "P13",
          Q7 = "P14", Q8 = "P15", Q9 = "P16", Q10 = "P17")

anexar_local <- function(q) {
  mf <- model.frame(modelos[[q]])
  base <- if (nrow(mf) == nrow(d)) d else d[d$Sexo != "Outros", ]
  stopifnot(nrow(base) == nrow(mf))
  if ("Regiao" %in% names(mf)) {
    stopifnot(all(as.character(mf$Regiao) == base$Regiao),
              all(as.character(mf$Sexo) == base$Sexo),
              all((mf$Idade == "Até_20_anos") == (base$Idade == "Entre_10_a_20_anos")))
  }
  if ("P5" %in% names(mf)) stopifnot(all(as.character(mf$P5) == base$P5))
  if (q %in% names(item)) {
    y <- mf[[1]]
    stopifnot(all(as.integer(as.character(y)) == as.integer(base[[item[q]]] %in% concorda)))
  }
  if (q == "Q15") stopifnot(all(as.character(mf$P21) == base$P21))
  mf$Local <- factor(base$Local)
  mf
}
dados_q <- setNames(lapply(names(modelos), anexar_local), names(modelos))

# Os modelos salvos reproduzem a Tabela S1?
repro <- bind_rows(lapply(names(modelos), function(q) {
  cf <- coef(modelos[[q]])
  data.frame(Q = q, Efeito_freq = names(cf), beta_rds = unname(cf))
})) %>% inner_join(s1[, c("Q", "Efeito_freq", "Beta_freq")], by = c("Q", "Efeito_freq"))
stopifnot(nrow(repro) == nrow(s1), max(abs(repro$beta_rds - repro$Beta_freq)) < 1e-6)
cat("Conferência OK: 165 coeficientes dos modelos salvos = Tabela S1\n")

nucleo <- s1 %>% filter(p_freq < 0.05, Pd >= 0.975, Q != "Q11") %>% select(Q, Efeito_freq)
cat("Contrastes do núcleo:", nrow(nucleo), "\n")

# ---------------------------------------------------------------------
# A. Separação e Firth
# ---------------------------------------------------------------------
binarios <- setdiff(names(modelos), "Q11")
sep <- bind_rows(lapply(binarios, function(q) {
  mf <- dados_q[[q]]; f <- formula(modelos[[q]])
  det <- glm(f, data = mf, family = binomial(), method = "detect_separation")
  inf <- det$coefficients[!is.finite(det$coefficients)]
  data.frame(Q = q, n = nrow(mf), eventos = sum(as.integer(as.character(mf[[1]]))),
             parametros = length(coef(modelos[[q]])),
             eventos_minoritarios_por_parametro =
               round(min(table(mf[[1]])) / (length(coef(modelos[[q]])) - 1), 1),
             separacao_detectada = isTRUE(det$outcome),
             coeficientes_infinitos = paste(names(inf), inf, sep = "=", collapse = "; "))
}))
print(sep)

firth <- bind_rows(lapply(binarios, function(q) {
  mf <- dados_q[[q]]
  mf[[1]] <- as.integer(as.character(mf[[1]]))
  m <- logistf(formula(modelos[[q]]), data = mf,
               control = logistf.control(maxit = 5000, maxstep = 0.5),
               plcontrol = logistpl.control(maxit = 5000))
  data.frame(Q = q, Efeito_freq = m$terms, OR_firth = exp(m$coefficients),
             IC_firth_inf = exp(m$ci.lower), IC_firth_sup = exp(m$ci.upper),
             p_firth = m$prob, row.names = NULL)
}))

comp_f <- s1 %>%
  select(Q, Efeito_freq, OR_freq, IC_freq_inf, IC_freq_sup, p_freq,
         OR_bayes, ETI_bayes_inf, ETI_bayes_sup, Pd) %>%
  inner_join(firth, by = c("Q", "Efeito_freq")) %>%
  mutate(nucleo = paste(Q, Efeito_freq) %in% paste(nucleo$Q, nucleo$Efeito_freq),
         mesma_direcao_ML_Firth = sign(log(OR_freq)) == sign(log(OR_firth)),
         evid_ML = p_freq < 0.05, evid_Firth = p_firth < 0.05, evid_Bayes = Pd >= 0.975)

cat("\n--- Firth x ML nos", nrow(comp_f), "contrastes binários ---\n")
cat("Mesma direção ML x Firth:", sum(comp_f$mesma_direcao_ML_Firth), "\n")
cat("Evidência ML:", sum(comp_f$evid_ML), "| Firth:", sum(comp_f$evid_Firth),
    "| Bayes:", sum(comp_f$evid_Bayes), "\n")
disc <- comp_f %>% filter(evid_ML != evid_Bayes)
cat("Discordâncias ML x Bayes:", nrow(disc), "| das quais Firth também sem evidência:",
    sum(!disc$evid_Firth[disc$evid_ML]), "\n")
cat("\n--- Núcleo sob Firth ---\n")
print(comp_f %>% filter(nucleo) %>%
        transmute(Q, Efeito_freq, ML = sprintf("%.2f (%.2f-%.2f)", OR_freq, IC_freq_inf, IC_freq_sup),
                  Firth = sprintf("%.2f (%.2f-%.2f) p=%.4f", OR_firth, IC_firth_inf, IC_firth_sup, p_firth),
                  Bayes = sprintf("%.2f (%.2f-%.2f)", OR_bayes, ETI_bayes_inf, ETI_bayes_sup)))

# Q11 (ordinal): células vazias preditor x categoria do desfecho
mf11 <- dados_q[["Q11"]]
vazias <- bind_rows(lapply(setdiff(names(mf11), c("P22", "Local", "(weights)")), function(v) {
  t <- table(mf11[[v]], mf11$P22)
  data.frame(preditor = v, celulas = length(t), celulas_zero = sum(t == 0), celulas_menor5 = sum(t < 5))
}))
cat("\n--- Q11: células por preditor x categoria ---\n"); print(vazias)

write_xlsx(list(deteccao_separacao = sep, ML_Firth_Bayes = comp_f, Q11_celulas = vazias),
           file.path(sai, "auditoria_separacao_harmonizados.xlsx"))

# ---------------------------------------------------------------------
# B. Local de coleta
# ---------------------------------------------------------------------
# Q13: desfecho P23 (Sim) em função da área de residência
mf13 <- data.frame(P23_bin = as.integer(d$P23 == "Sim"),
                   Regiao = factor(d$Regiao, levels = c("Zona_urbana", "Zona_rural")),
                   Local = factor(d$Local))
cat("\nP23:", paste(names(table(d$P23)), table(d$P23), collapse = " | "), "\n")
formulas <- c(setNames(lapply(binarios, function(q) formula(modelos[[q]])), binarios),
              list(Q13 = P23_bin ~ Regiao))
bases <- c(dados_q[binarios], list(Q13 = mf13))

ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 5e5))
gl <- lapply(names(formulas), function(q) {
  mf <- bases[[q]]; mf[[1]] <- as.integer(as.character(mf[[1]]))
  avisos <- character(0)
  m <- withCallingHandlers(
    glmer(update(formulas[[q]], . ~ . + (1 | Local)), data = mf, family = binomial,
          nAGQ = 25, control = ctrl),
    warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") })
  m0 <- glm(formulas[[q]], data = mf, family = binomial)
  s <- coef(summary(m)); termo <- rownames(s)
  sd_loc <- attr(VarCorr(m)$Local, "stddev")[[1]]
  gl_t <- nlevels(mf$Local) - 2          # g.l. conservador para preditor entre locais
  crit <- ifelse(termo == "RegiaoZona_rural", qt(0.975, gl_t), qnorm(0.975))
  list(
    ef = data.frame(Q = q, Efeito_freq = termo,
                    OR_sem_local = exp(coef(m0)[termo]),
                    OR_com_local = exp(s[, 1]),
                    IC_inf = exp(s[, 1] - crit * s[, 2]), IC_sup = exp(s[, 1] + crit * s[, 2]),
                    row.names = NULL) %>% filter(Efeito_freq != "(Intercept)"),
    mod = data.frame(Q = q, n = nrow(mf), dp_intercepto_local = sd_loc,
                     ICC = sd_loc^2 / (sd_loc^2 + pi^2 / 3),
                     singular = isSingular(m), avisos = paste(unique(avisos), collapse = " | ")))
})
ef_local <- bind_rows(lapply(gl, `[[`, "ef"))
resumo_local <- bind_rows(lapply(gl, `[[`, "mod"))
chave_nucleo <- c(paste(nucleo$Q, nucleo$Efeito_freq), "Q13 RegiaoZona_rural")
ef_local <- ef_local %>%
  mutate(nucleo = paste(Q, Efeito_freq) %in% chave_nucleo,
         mantido = sign(log(OR_com_local)) == sign(log(OR_sem_local)) & (IC_inf > 1 | IC_sup < 1))
cat("\n--- Intercepto aleatório por local ---\n"); print(resumo_local)
cat("\n--- Núcleo (+ Q13) com intercepto por local ---\n")
print(ef_local %>% filter(nucleo) %>%
        transmute(Q, Efeito_freq, sem_local = sprintf("%.2f", OR_sem_local),
                  com_local = sprintf("%.2f (%.2f-%.2f)", OR_com_local, IC_inf, IC_sup), mantido))

# Exclusão de um local por vez
loo <- bind_rows(lapply(seq_len(length(chave_nucleo)), function(i) {
  q <- sub(" .*", "", chave_nucleo[i]); termo <- sub("^[^ ]+ ", "", chave_nucleo[i])
  mf <- bases[[q]]; mf[[1]] <- as.integer(as.character(mf[[1]]))
  bind_rows(lapply(levels(mf$Local), function(L) {
    m <- suppressWarnings(glm(formulas[[q]], data = mf[mf$Local != L, ], family = binomial))
    s <- coef(summary(m))
    if (!termo %in% rownames(s)) return(NULL)
    data.frame(Q = q, Efeito_freq = termo, local_excluido = L,
               OR = exp(s[termo, 1]), p = s[termo, 4])
  }))
}))
loo_res <- loo %>% group_by(Q, Efeito_freq) %>%
  summarise(OR_min = min(OR), OR_max = max(OR), p_max = max(p),
            local_p_max = local_excluido[which.max(p)],
            direcao_estavel = all(OR > 1) | all(OR < 1),
            exclusoes_sem_evidencia = sum(p >= 0.05), .groups = "drop")
cat("\n--- Exclusão de um local por vez ---\n"); print(as.data.frame(loo_res))

write_xlsx(list(modelos_com_local = resumo_local, efeitos_com_local = ef_local,
                um_local_por_vez = loo_res, detalhe_exclusoes = loo),
           file.path(sai, "sensibilidade_local_coleta.xlsx"))
writeLines(capture.output(sessionInfo()), file.path(sai, "sessionInfo_sensibilidades.txt"))
cat("\nFIM\n")
