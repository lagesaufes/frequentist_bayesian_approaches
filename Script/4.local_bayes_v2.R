# =====================================================================
# 4. Modelos Bayesianos com intercepto aleatório por local (v.2)
#
# Definido ANTES de ver os resultados:
#  - Mesmas fórmulas dos modelos principais + (1 | Local).
#  - Coeficientes Normal(0,1); intercepto Normal(0;2,5), sem reescalonar.
#  - Desvio-padrão entre locais: exponencial com média 2,5 (principal)
#    e média 1 (sensibilidade).
#  - 4 cadeias, 4000 iterações (2000 de aquecimento), semente 12345,
#    adapt_delta 0,99.
#  - Q1-Q10, Q13, Q15 e as modalidades da Q14. Q11 e Q12 (ordinais, odds
#    proporcionais violadas) ficam de fora.
#
# Uso:  Rscript 4.local_bayes_v2.R "<pasta v.2>"
# =====================================================================
suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(writexl)
  library(rstanarm); library(lme4)
})
options(mc.cores = 4, width = 160)

args <- commandArgs(trailingOnly = TRUE)
raiz <- if (length(args)) args[1] else normalizePath("..")
ent  <- file.path(raiz, "Saídas brutas", "resultados_integrados")
sai  <- file.path(raiz, "Saídas brutas", "revisao_v2")
arq  <- file.path(raiz, "Script", "dados", "dados_unificados.xlsx")

modelos <- readRDS(file.path(ent, "auditoria", "modelos_frequentistas_harmonizados.rds"))
d <- as.data.frame(read_excel(arq, sheet = 1))

bases <- list(); formulas <- list()
for (q in setdiff(names(modelos), "Q11")) {
  mf <- model.frame(modelos[[q]])
  b <- if (nrow(mf) == nrow(d)) d else d[d$Sexo != "Outros", ]
  mf$Local <- factor(b$Local); mf[[1]] <- as.integer(as.character(mf[[1]]))
  bases[[q]] <- mf; formulas[[q]] <- formula(modelos[[q]])
}
bases$Q13 <- data.frame(P23_bin = as.integer(d$P23 == "Sim"),
                        Regiao = factor(d$Regiao, levels = c("Zona_urbana", "Zona_rural")),
                        Local = factor(d$Local))
formulas$Q13 <- P23_bin ~ Regiao

# Q14: matriz indivíduo x modalidade (mesmo preparo do script principal)
aba2 <- suppressMessages(read_excel(arq, sheet = "P7"))
acoes <- aba2 %>%
  select(Id, Tipo = `...2`, Localizacao = `Localização_grupo`, Acao = `Ações...4`) %>%
  fill(Id, Tipo, Localizacao, .direction = "down") %>%
  filter(!is.na(Id), !is.na(Tipo), !is.na(Acao)) %>%
  mutate(Id = as.character(Id),
         Tipo = factor(ifelse(trimws(Tipo) == "Formal", "Formal", "Não Formal"),
                       levels = c("Não Formal", "Formal")))
ind <- acoes %>% distinct(Id, Tipo)
stopifnot(!anyDuplicated(ind$Id))
ind$Local <- factor(d$Local[match(ind$Id, as.character(d$Id))])
stopifnot(!anyNA(ind$Local))
# Na Q14 vale o Tipo da aba P7, como no script principal. Divergências entre abas são listadas.
diverg <- ind$Id[(ind$Tipo == "Formal") != (d$Tipo[match(ind$Id, as.character(d$Id))] == "Formal")]
cat("Q14: indivíduos =", nrow(ind), "| modalidades =", n_distinct(acoes$Acao),
    "| Ids com Tipo divergente entre abas:", paste(diverg, collapse = ","),
    "| Ids sem registro na aba P7:", paste(setdiff(d$Id, ind$Id), collapse = ","), "\n")
mods <- sort(unique(acoes$Acao))
for (a in mods) {
  y <- as.integer(ind$Id %in% acoes$Id[acoes$Acao == a])
  if (length(unique(y)) < 2) { cat("Modalidade sem variação:", a, "\n"); next }
  chave <- paste0("Q14|", a)
  bases[[chave]] <- data.frame(Participou = y, Tipo = ind$Tipo, Local = ind$Local)
  formulas[[chave]] <- Participou ~ Tipo
}

ajustar <- function(chave, escala_sd) {
  mf <- bases[[chave]]
  f <- update(formulas[[chave]], . ~ . + (1 | Local))
  m <- stan_glmer(f, data = mf, family = binomial(),
                  prior = normal(0, 1, autoscale = FALSE),
                  prior_intercept = normal(0, 2.5, autoscale = FALSE),
                  prior_covariance = decov(shape = 1, scale = escala_sd),
                  chains = 4, iter = 4000, warmup = 2000, seed = 12345,
                  adapt_delta = 0.99, refresh = 0)
  p <- as.matrix(m)
  fix <- setdiff(names(fixef(m)), "(Intercept)")
  s <- summary(m)
  diag <- data.frame(
    modelo = chave, escala_sd = escala_sd, n = nrow(mf),
    rhat_max = max(s[, "Rhat"], na.rm = TRUE), neff_min = min(s[, "n_eff"], na.rm = TRUE),
    divergencias = sum(rstan::get_divergent_iterations(m$stanfit)),
    dp_local = median(sqrt(p[, grep("^Sigma\\[Local", colnames(p))])))
  ef <- bind_rows(lapply(fix, function(t) {
    b <- p[, t]
    data.frame(modelo = chave, escala_sd = escala_sd, Efeito_freq = t,
               OR = exp(median(b)), ETI_inf = exp(quantile(b, .025, names = FALSE)),
               ETI_sup = exp(quantile(b, .975, names = FALSE)),
               Pd = max(mean(b > 0), mean(b < 0)))
  }))
  list(diag = diag, ef = ef)
}

res <- list()
for (esc in c(2.5, 1)) for (chave in names(bases)) {
  cat("ajustando", chave, "| escala", esc, "\n")
  res[[paste(chave, esc)]] <- ajustar(chave, esc)
}
diag <- bind_rows(lapply(res, `[[`, "diag"))
ef <- bind_rows(lapply(res, `[[`, "ef"))

# Q14 frequentista: sem e com intercepto por local
q14f <- bind_rows(lapply(grep("^Q14", names(bases), value = TRUE), function(chave) {
  mf <- bases[[chave]]
  m0 <- suppressWarnings(glm(Participou ~ Tipo, data = mf, family = binomial))
  m1 <- suppressMessages(suppressWarnings(
    glmer(Participou ~ Tipo + (1 | Local), data = mf, family = binomial, nAGQ = 25,
          control = glmerControl(optimizer = "bobyqa"))))
  s0 <- coef(summary(m0)); s1 <- coef(summary(m1)); crit <- qt(0.975, nlevels(mf$Local) - 2)
  data.frame(modelo = chave,
             OR_sem_local = exp(s0[2, 1]), IC0_inf = exp(s0[2, 1] - 1.96 * s0[2, 2]),
             IC0_sup = exp(s0[2, 1] + 1.96 * s0[2, 2]), p_sem_local = s0[2, 4],
             OR_com_local = exp(s1[2, 1]), IC1_inf = exp(s1[2, 1] - crit * s1[2, 2]),
             IC1_sup = exp(s1[2, 1] + crit * s1[2, 2]),
             dp_local = attr(VarCorr(m1)$Local, "stddev")[[1]])
}))

write_xlsx(list(efeitos = ef, diagnosticos = diag, Q14_frequentista = q14f),
           file.path(sai, "sensibilidade_local_bayes.xlsx"))
writeLines(capture.output(sessionInfo()), file.path(sai, "sessionInfo_local_bayes.txt"))

cat("\nDiagnósticos: rhat máx =", max(diag$rhat_max), "| n_eff mín =", min(diag$neff_min),
    "| divergências =", sum(diag$divergencias), "\n")
cat("\n--- efeitos (principal, escala 2,5), exceto Q14 ---\n")
print(ef %>% filter(escala_sd == 2.5, !grepl("^Q14", modelo), Pd >= 0.9) %>%
        mutate(across(c(OR, ETI_inf, ETI_sup), ~ round(.x, 2)), Pd = round(Pd, 4)))
cat("\n--- Q14 ---\n")
print(ef %>% filter(grepl("^Q14", modelo)) %>%
        mutate(across(c(OR, ETI_inf, ETI_sup), ~ round(.x, 2)), Pd = round(Pd, 3)))
print(q14f %>% mutate(across(where(is.numeric), ~ round(.x, 3))))
cat("\nFIM\n")
