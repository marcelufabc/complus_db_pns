# clear the workspace
rm(list = ls()) # clear the workspace

#Lendo pacotes necessários
library(survey)
library(ggplot2)
library(dplyr)
library(tictoc)
library(foreign)
library(forcats)
library(tidyverse)
library(readxl) # Trabalhar com excel
library(writexl)

# Get and set working directory
#setwd("~/Dropbox/Doutorado UFABC/Tese/Artigo_1")
setwd("C:/Users/makaw/Meus_Documentos/CEBRAP/Marcel/Dados/PNS")

#Carregando banco de dados para R 
load("C:/Users/makaw/Meus_Documentos/CEBRAP/Marcel/Dados/PNS/pns-2013.rdata")
load("C:/Users/makaw/Meus_Documentos/CEBRAP/Marcel/Dados/PNS/pns-2019.rdata")
#pns2013_exames <- read_excel(paste0("pns-2013_exames.xlsx")) %>% data.frame()


################################################
################ 2013 ##########################
#Selecionando registros válidos e calculando peso amostral - summary de verificação
pns2013.1<- pns2013 %>% filter(M001==1) 
########## Calculo Definitivo
calc_prev_var <- function(data, nome, ano = 2013) {
  
  # ---- Aplicar critérios oficiais ----
  data_proc <- data %>%
    filter(M001 == 1) %>%
    mutate(
      peso_morador_selec = V00291 * (60202 / 145572211),
      Q004P = if_else(Q030 == 1, 1, 2, missing = 2),
      faixa_idade = case_when(
        C008 >= 18 & C008 <= 24 ~ "18-24",
        C008 >= 25 & C008 <= 34 ~ "25-34",
        C008 >= 35 & C008 <= 44 ~ "35-44",
        C008 >= 45 & C008 <= 54 ~ "45-54",
        C008 >= 55 & C008 <= 64 ~ "55-64",
        C008 >= 65             ~ "65+",
        TRUE ~ NA_character_
      ),
      imc = W00103 / ( (W00203/100)^2 ),
      faixa_imc = case_when(
        imc < 25              ~ "Normal",
        imc >= 25 & imc < 30  ~ "Acima do peso",
        imc >= 30             ~ "Obeso",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(!is.na(peso_morador_selec))
  
  # ---- Desenho amostral oficial ----
  desenho <- svydesign(
    id = ~UPA_PNS,
    strata = ~V0024,
    weights = ~peso_morador_selec,
    data = data_proc,
    nest = TRUE
  )
  
  # ---- Fórmula fixa: prevalência de diabetes diagnosticado ----
  f <- ~I(Q004P == 1)
  
  # ---- Função auxiliar com fallback ----
  calc_one <- function(design, sexo_label, estrato_label) {
    prev <- tryCatch(
      svyciprop(f, design = design, method = "logit", level = 0.95),
      error = function(e) NULL,
      warning = function(w) NULL
    )
    if (is.null(prev)) {
      prev <- svyciprop(f, design = design, method = "xlogit", level = 0.95)
    }
    
    est <- as.numeric(coef(prev))
    ci  <- as.numeric(confint(prev))
    
    tibble(
      grupo = nome,
      estrato = estrato_label,
      sexo = sexo_label,
      variavel = "Diabetes (diagnóstico médico)",
      ano = ano,
      prevalencia = round(est, 4),
      ic_low = round(ci[1], 4),
      ic_high = round(ci[2], 4)
    )
  }
  
  # ---- Estratos principais ----
  estratos <- list(
    "Total"        = desenho,
    "Fumante"      = subset(desenho, P050 %in% c(1, 2)),
    "Não fumante"  = subset(desenho, P050 == 3)
  )
  
  # ---- Estratos por idade ----
  idades <- c("18-24","25-34","35-44","45-54","55-64","65+")
  for (i in idades) {
    estratos[[i]] <- subset(desenho, faixa_idade == i)
  }
  
  # ---- Estratos por hipertensão ----
  estratos[["Hipertensão"]]     <- subset(desenho, Q002 == 1)
  estratos[["Sem hipertensão"]] <- subset(desenho, Q002 %in% c(2,3))
  
  # ---- Estratos por colesterol ----
  estratos[["Colesterol alto"]] <- subset(desenho, Q006 == 1)
  estratos[["Sem colesterol"]]  <- subset(desenho, Q006 == 2)
  
  # ---- Estratos por doença renal ----
  estratos[["Doença renal"]]     <- subset(desenho, Q124 == 1)
  estratos[["Sem doença renal"]] <- subset(desenho, Q124 == 2)
  
  # ---- Estratos por raça/cor ----
  estratos[["Branco"]] <- subset(desenho, C009 == 1)
  estratos[["Preto"]]  <- subset(desenho, C009 == 2)
  estratos[["Pardo"]]  <- subset(desenho, C009 == 4)
  
  # ---- Estratos por IMC ----
  estratos[["Normal"]]       <- subset(desenho, faixa_imc == "Normal")
  estratos[["Acima do peso"]] <- subset(desenho, faixa_imc == "Acima do peso")
  estratos[["Obeso"]]        <- subset(desenho, faixa_imc == "Obeso")
  
  # ---- Loop estrato × sexo ----
  map_dfr(names(estratos), function(e) {
    d <- estratos[[e]]
    
    bind_rows(
      calc_one(d, "Total", e),
      calc_one(subset(d, C006 == 1), "Masculino", e),
      calc_one(subset(d, C006 == 2), "Feminino", e)
    )
  })
}

dados_brasil   <- pns2013.1
dados_sp       <- pns2013.1 %>% filter(V0001 == 35)
dados_for      <- pns2013.1 %>% filter(V0001 == 23)
dados_sp_cap   <- pns2013.1 %>% filter(V0001 == 35, V0031 == 1)
dados_for_cap  <- pns2013.1 %>% filter(V0001 == 23, V0031 == 1)

bases <- list(
  "Brasil"              = dados_brasil,
  "São Paulo"           = dados_sp,
  "Ceará"               = dados_for,
  "São Paulo - Capital" = dados_sp_cap,
  "Fortaleza - Capital" = dados_for_cap
)

variaveis <- c("Q030")

resultados_2013 <- map_dfr(variaveis, function(v) {
  map_dfr(names(bases), function(nome) {
    calc_prev_var(bases[[nome]], v, nome)
  })
})

#saveRDS(resultados_2013, "resultados_2013.rds")
resultados_2013 <- readRDS("resultados_2013.rds")


################################################
################ 2019 ##########################
#Selecionando registros válidos e calculando peso amostral - summary de verificação
pns2019.1<- pns2019 %>% filter(V0025A==1) 
########## Calculo Definitivo
calc_prev_var <- function(data, nome, ano = 2019) {
  
  # ---- Aplicar critérios oficiais ----
  data_proc <- data %>%
    filter(V0025A==1) %>%
    mutate(
      peso_morador_selec = V00291 * (94114/168426190),
      Q004P = if_else(Q03001 == 1, 1, 2, missing = 2),
      faixa_idade = case_when(
        C008 >= 18 & C008 <= 24 ~ "18-24",
        C008 >= 25 & C008 <= 34 ~ "25-34",
        C008 >= 35 & C008 <= 44 ~ "35-44",
        C008 >= 45 & C008 <= 54 ~ "45-54",
        C008 >= 55 & C008 <= 64 ~ "55-64",
        C008 >= 65             ~ "65+",
        TRUE ~ NA_character_
      ),
      imc = W00103 / ( (W00203/100)^2 ),
      faixa_imc = case_when(
        imc < 25              ~ "Normal",
        imc >= 25 & imc < 30  ~ "Acima do peso",
        imc >= 30             ~ "Obeso",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(!is.na(peso_morador_selec))
  
  # ---- Desenho amostral oficial ----
  desenho <- svydesign(
    id = ~UPA_PNS,
    strata = ~V0024,
    weights = ~peso_morador_selec,
    data = data_proc,
    nest = TRUE
  )
  
  # ---- Fórmula fixa: prevalência de diabetes diagnosticado ----
  f <- ~I(Q004P == 1)
  
  # ---- Função auxiliar com fallback ----
  calc_one <- function(design, sexo_label, estrato_label) {
    prev <- tryCatch(
      svyciprop(f, design = design, method = "logit", level = 0.95),
      error = function(e) NULL,
      warning = function(w) NULL
    )
    if (is.null(prev)) {
      prev <- svyciprop(f, design = design, method = "xlogit", level = 0.95)
    }
    
    est <- as.numeric(coef(prev))
    ci  <- as.numeric(confint(prev))
    
    tibble(
      grupo = nome,
      estrato = estrato_label,
      sexo = sexo_label,
      variavel = "Diabetes (diagnóstico médico)",
      ano = ano,
      prevalencia = round(est, 4),
      ic_low = round(ci[1], 4),
      ic_high = round(ci[2], 4)
    )
  }
  
  # ---- Estratos principais ----
  estratos <- list(
    "Total"        = desenho,
    "Fumante"      = subset(desenho, P050 %in% c(1, 2)),
    "Não fumante"  = subset(desenho, P050 == 3)
  )
  
  # ---- Estratos por idade ----
  idades <- c("18-24","25-34","35-44","45-54","55-64","65+")
  for (i in idades) {
    estratos[[i]] <- subset(desenho, faixa_idade == i)
  }
  
  # ---- Estratos por hipertensão ----
  estratos[["Hipertensão"]]     <- subset(desenho, Q00201 == 1)
  estratos[["Sem hipertensão"]] <- subset(desenho, Q00201 %in% c(2,3))
  
  # ---- Estratos por colesterol ----
  estratos[["Colesterol alto"]] <- subset(desenho, Q060 == 1)
  estratos[["Sem colesterol"]]  <- subset(desenho, Q060 == 2)
  
  # ---- Estratos por doença renal ----
  estratos[["Doença renal"]]     <- subset(desenho, Q124 == 1)
  estratos[["Sem doença renal"]] <- subset(desenho, Q124 == 2)
  
  # ---- Estratos por raça/cor ----
  estratos[["Branco"]] <- subset(desenho, C009 == 1)
  estratos[["Preto"]]  <- subset(desenho, C009 == 2)
  estratos[["Pardo"]]  <- subset(desenho, C009 == 4)
  
  # ---- Estratos por IMC ----
  estratos[["Normal"]]       <- subset(desenho, faixa_imc == "Normal")
  estratos[["Acima do peso"]] <- subset(desenho, faixa_imc == "Acima do peso")
  estratos[["Obeso"]]        <- subset(desenho, faixa_imc == "Obeso")
  
  # ---- Loop estrato × sexo ----
  map_dfr(names(estratos), function(e) {
    d <- estratos[[e]]
    
    bind_rows(
      calc_one(d, "Total", e),
      calc_one(subset(d, C006 == 1), "Masculino", e),
      calc_one(subset(d, C006 == 2), "Feminino", e)
    )
  })
}

dados_brasil   <- pns2019.1
dados_sp       <- pns2019.1 %>% filter(V0001 == 35)
dados_for      <- pns2019.1 %>% filter(V0001 == 23)
dados_sp_cap   <- pns2019.1 %>% filter(V0001 == 35, V0031 == 1)
dados_for_cap  <- pns2019.1 %>% filter(V0001 == 23, V0031 == 1)

bases <- list(
  "Brasil"              = dados_brasil,
  "São Paulo"           = dados_sp,
  "Ceará"               = dados_for,
  "São Paulo - Capital" = dados_sp_cap,
  "Fortaleza - Capital" = dados_for_cap
)

variaveis <- c("Q03001")

resultados_2019 <- map_dfr(variaveis, function(v) {
  map_dfr(names(bases), function(nome) {
    calc_prev_var(bases[[nome]], v, nome)
  })
})

#saveRDS(resultados_2019, "resultados_2019.rds")
resultados_2019 <- readRDS("resultados_2019.rds")

#juntando bases
resultados_2013 <- resultados_2013 %>% rename(CEP = ano)
resultados_2013$ano <- 2013
resultados_2019 <- resultados_2019 %>% rename(CEP = ano)
resultados_2019$ano <- 2019
resultados_pns <- rbind(resultados_2013, resultados_2019)


####################### Gráficos DB #######################
###########################################################

#### Geral
gDB_geral <- ggplot(resultados_pns[resultados_pns$estrato == "Total", ], 
       aes(x = ano, y = prevalencia, fill = sexo)) + 
  geom_bar(stat = "identity", position = "dodge") + 
  labs(x = "Ano", y = "Prevalência Diabetes") + 
  facet_wrap(~ CEP, scales = "free_x") + 
  geom_text(aes(label = paste0(round(prevalencia * 100, 2), "%")), position = position_dodge(5.2), 
            vjust = -0.5, size = 3.5, color = "black") + 
  geom_errorbar(aes(ymin = ic_low, ymax = ic_high), position = position_dodge(width = 5.2), 
                width = 0.2, color = "#2F4F4F") + 
  scale_y_continuous(limits = c(0, 0.15)) + 
  scale_x_continuous(breaks = c(2013, 2019)) +
  theme_minimal(base_size = 15) + 
  theme(legend.position = "bottom", 
        plot.title = element_text(size = 20, hjust = 0.5), 
        plot.subtitle = element_text(size = 10), 
        plot.caption = element_text(size = 10), 
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 8), 
        axis.text.y = element_text(size = 8), strip.text = element_text(size = 12))
# Salvar o gráfico em SVG
ggsave("Graficos/gDB_geral.svg", plot = gDB_geral, width = 10, height = 8, dpi = 300, device = "svg")


#### Fumante
gDB_fumante <- ggplot(resultados_pns[resultados_pns$estrato %in% c("Fumante", "Não fumante"), ],
       aes(x = factor(ano), y = prevalencia, fill = sexo)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(x = "Ano", y = "Prevalência Diabetes", fill = "Sexo") +
  facet_wrap(~ CEP + estrato) +
  geom_text(aes(label = paste0(round(prevalencia * 100, 2), "%")),
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3,
            color = "black") +
  geom_errorbar(aes(ymin = ic_low, ymax = ic_high),
                position = position_dodge(width = 0.9),
                width = 0.2, color = "#2F4F4F") +
  scale_y_continuous(limits = c(0, 0.15)) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(size = 20, hjust = 0.5),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 8),
    strip.text = element_text(size = 12)
  )
# Salvar o gráfico em SVG
ggsave("Graficos/gDB_fumante.svg", plot = gDB_fumante, width = 12, height = 7, dpi = 300, device = "svg")


#### Hipertensão
gDB_hipertensão <- ggplot(resultados_pns[resultados_pns$estrato %in% c("Hipertensão", "Sem hipertensão"), ],
                      aes(x = factor(ano), y = prevalencia, fill = sexo)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(x = "Ano", y = "Prevalência Diabetes", fill = "Sexo") +
  facet_wrap(~ CEP + estrato) +
  geom_text(aes(label = paste0(round(prevalencia * 100, 2), "%")),
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3,
            color = "black") +
  geom_errorbar(aes(ymin = ic_low, ymax = ic_high),
                position = position_dodge(width = 0.9),
                width = 0.2, color = "#2F4F4F") +
  scale_y_continuous(limits = c(0, 0.5)) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(size = 20, hjust = 0.4),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 8),
    strip.text = element_text(size = 12)
  )
# Salvar o gráfico em SVG
ggsave("Graficos/gDB_hipertensão.svg", plot = gDB_hipertensão, width = 12, height = 7, dpi = 300, device = "svg")


#### Renal
gDB_renal <- ggplot(resultados_pns[resultados_pns$estrato %in% c("Doença renal", "Sem doença renal"), ],
                          aes(x = factor(ano), y = prevalencia, fill = sexo)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(x = "Ano", y = "Prevalência Diabetes", fill = "Sexo") +
  facet_wrap(~ CEP + estrato) +
  geom_text(aes(label = paste0(round(prevalencia * 100, 2), "%")),
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3,
            color = "black") +
  geom_errorbar(aes(ymin = ic_low, ymax = ic_high),
                position = position_dodge(width = 0.9),
                width = 0.2, color = "#2F4F4F") +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(size = 20, hjust = 0.4),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 8),
    strip.text = element_text(size = 12)
  )
# Salvar o gráfico em SVG
ggsave("Graficos/gDB_renal.svg", plot = gDB_renal, width = 12, height = 7, dpi = 300, device = "svg")


#### Obesidade
gDB_obesidade <- ggplot(resultados_pns[resultados_pns$estrato %in% c("Obeso", "Normal"), ],
                    aes(x = factor(ano), y = prevalencia, fill = sexo)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(x = "Ano", y = "Prevalência Diabetes", fill = "Sexo") +
  facet_wrap(~ CEP + estrato) +
  geom_text(aes(label = paste0(round(prevalencia * 100, 2), "%")),
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3,
            color = "black") +
  geom_errorbar(aes(ymin = ic_low, ymax = ic_high),
                position = position_dodge(width = 0.9),
                width = 0.2, color = "#2F4F4F") +
  scale_y_continuous(limits = c(0, 0.35)) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(size = 20, hjust = 0.4),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 8),
    strip.text = element_text(size = 12)
  )
# Salvar o gráfico em SVG
ggsave("Graficos/gDB_obesidade.svg", plot = gDB_obesidade, width = 12, height = 7, dpi = 300, device = "svg")



#### Raça/Cor
gDB_raca_cor <- ggplot(resultados_pns[resultados_pns$estrato %in% c("Branco", "Preto"), ],
                        aes(x = factor(ano), y = prevalencia, fill = sexo)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(x = "Ano", y = "Prevalência Diabetes", fill = "Sexo") +
  facet_wrap(~ CEP + estrato) +
  geom_text(aes(label = paste0(round(prevalencia * 100, 2), "%")),
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3,
            color = "black") +
  geom_errorbar(aes(ymin = ic_low, ymax = ic_high),
                position = position_dodge(width = 0.9),
                width = 0.2, color = "#2F4F4F") +
  scale_y_continuous(limits = c(0, 0.5)) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(size = 20, hjust = 0.4),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 8),
    strip.text = element_text(size = 12)
  )
# Salvar o gráfico em SVG
ggsave("Graficos/gDB_raca_cor.svg", plot = gDB_raca_cor, width = 12, height = 7, dpi = 300, device = "svg")


#### Faixa Etária
gDB_fxetaria <- ggplot(resultados_pns[resultados_pns$estrato %in% c("45-54", "65+"), ],
                       aes(x = factor(ano), y = prevalencia, fill = sexo)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(x = "Ano", y = "Prevalência Diabetes", fill = "Sexo") +
  facet_wrap(~ CEP + estrato) +
  geom_text(aes(label = paste0(round(prevalencia * 100, 2), "%")),
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3,
            color = "black") +
  geom_errorbar(aes(ymin = ic_low, ymax = ic_high),
                position = position_dodge(width = 0.9),
                width = 0.2, color = "#2F4F4F") +
  scale_y_continuous(limits = c(0, 0.5)) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(size = 20, hjust = 0.4),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 8),
    strip.text = element_text(size = 12)
  )
# Salvar o gráfico em SVG
ggsave("Graficos/gDB_fxetaria.svg", plot = gDB_fxetaria, width = 12, height = 7, dpi = 300, device = "svg")


#### Colesterol
gDB_colesterol <- ggplot(resultados_pns[resultados_pns$estrato %in% c("Colesterol alto", "Sem colesterol"), ],
                      aes(x = factor(ano), y = prevalencia, fill = sexo)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(x = "Ano", y = "Prevalência Diabetes", fill = "Sexo") +
  facet_wrap(~ CEP + estrato) +
  geom_text(aes(label = paste0(round(prevalencia * 100, 2), "%")),
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3,
            color = "black") +
  geom_errorbar(aes(ymin = ic_low, ymax = ic_high),
                position = position_dodge(width = 0.9),
                width = 0.2, color = "#2F4F4F") +
  scale_y_continuous(limits = c(0, 0.4)) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(size = 20, hjust = 0.5),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 8),
    strip.text = element_text(size = 12)
  )
# Salvar o gráfico em SVG
ggsave("Graficos/gDB_colesterol.svg", plot = gDB_colesterol, width = 12, height = 7, dpi = 300, device = "svg")



