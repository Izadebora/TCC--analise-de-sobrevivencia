table(dados_tcc_1$raca, dados_tcc_1$censura)
table(dados_tcc_1$pandemia, dados_tcc_1$censura)
dados_tcc_1$raca <- relevel(dados_tcc_1$raca, ref = "Pardo")

### modelo teste meu COTISTAS
modelo_L_1 <- survreg(
  Surv(tempo_sobrevivencia, censura) ~
    idade_ingresso +
    #raca +
    #segundo_grau_tipo_escola +
    #ingresso_1ano +
    taxa_reprovacao+
    #`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`,
    #materia_verao +
    pandemia ,
    #genero ,
    #reprova_c1,
    #reprova_apc,
  data = dados_tcc_1,
  dist = "weibull"); summary(modelo_L_1)

VIF(modelo_L_1)

modelo_L_1 <- survreg(
  Surv(tempo_sobrevivencia, censura)~ 1,
  data = dados_tcc_1,
  dist = "weibull"); summary(modelo_L_1)

#==============================================================================
######### Cakculando o residuo - COTISTAS #########
#==============================================================================
mf1 <- modelo_L_1$linear.predictors
indice <- seq_len(nrow(model.matrix(modelo_L_1)))

tempo1 <- dados_tcc_1$tempo_sobrevivencia[indice]
censura1 <- dados_tcc_1$censura[indice]

smod1 <- pnorm((-log(tempo1)+mf1)/modelo_L_1$scale)
ei1 <- (-log(smod1))

Kme1 <- survfit(Surv(ei1, censura1)~1, conf.int = F)
te1 <- Kme1$time
ste1 <- Kme1$surv
sexp1 <- exp(-te1)

plot(ste1, sexp1, xlab = "S(ei); Kaplan Meier", ylab = "S(ei): Exponencial")
plot(Kme1,  conf.int = F, xlab = "Residuos de Cox-Senll", ylab = "Curva de sobrevivência")
lines(te1, sexp1, lty=2, col=2)

# SÓ COM IRA
modelo_L_1 <- survreg(
  Surv(tempo_sobrevivencia, censura) ~
    ira +,
  data = dados_tcc_1,
  dist = "weibull"); summary(modelo_L_1)

km_c1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$reprova_c1, conf.int = T); summary(km_c1)
plot(km_c1, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$reprova_c1)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)


#===================================================================================
# VERIFICAÇÃO DE VARIAVEIS E DISTRIBUIÇÕES E TRANSFORMAÇÃO DE VARIÁVEIS
#===================================================================================

table(dados_tcc_1$`qtd_reprovacoes_CALCULO 1`, dados_tcc_1$censura)
table(dados_tcc_1$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, dados_tcc_1$censura)
table(dados_tcc_1$`qtd_reprovacoes_BANCOS DE DADOS`, dados_tcc_1$censura)
table(dados_tcc_1$`qtd_reprovacoes_SOFTWARE BASICO`, dados_tcc_1$censura)
## não passsaram não passaram na modelagem por ter pouca infromação

table(dados_tcc_1$`aprovado_final_CALCULO 1`, dados_tcc_1$censura)
table(dados_tcc_1$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, dados_tcc_1$censura)
table(dados_tcc_1$`aprovado_final_BANCOS DE DADOS`, dados_tcc_1$censura)

table(dados_tcc_1$`tentativas_CALCULO 1`, dados_tcc_1$censura)
table(dados_tcc_1$`tentativas_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, dados_tcc_1$censura)
table(dados_tcc_1$`tentativas_BANCOS DE DADOS`, dados_tcc_1$censura)

table(dados_tcc_1$`mencao_disciplina_CALCULO 1`, dados_tcc_1$censura)

##  mudando as variáveis calculo e apc
dados_tcc_1 <- dados_tcc_1 %>%
  mutate(
    reprova_c1 = case_when(
      `qtd_reprovacoes_CALCULO 1` == 0 ~ "0",
      `qtd_reprovacoes_CALCULO 1` == 1 ~ "1",
      `qtd_reprovacoes_CALCULO 1` >= 2 ~ "2+",
      TRUE ~ NA_character_
    ),
    
    reprova_apc = case_when(
      `qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` == 0 ~ "0",
      `qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` >= 1 ~ "1+",
      TRUE ~ NA_character_)
  )

# Transformar em fator
dados_tcc_1$reprova_c1 <- as.factor(dados_tcc_1$reprova_c1)
dados_tcc_1$reprova_apc <- as.factor(dados_tcc_1$reprova_apc)

#===================================================================================
# MODELO PARA NÃO COTISTAS
#===================================================================================

## NÃO COTISTA
modelo_A_0 <- survreg(
  Surv(tempo_sobrevivencia, censura) ~
    #idade_ingresso +
    #raca +
    #segundo_grau_tipo_escola +
    #ingresso_1ano +
    ira +
    materia_verao +
    pandemia +
    #genero +
    #`aprovado_final_BANCOS DE DADOS` +
    #`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` +
    `qtd_reprovacoes_CALCULO 1`,
  data = dados_tcc_0,
  dist = "weibull"); summary(modelo_A_0)

######### Cakculando o residuo - NÃO COTISTAS #########
mf0 <- modelo_A_0$linear.predictors
indice0 <- seq_len(nrow(model.matrix(modelo_A_0)))

tempo0 <- dados_tcc_0$tempo_sobrevivencia[indice0]
censura0 <- dados_tcc_0$censura[indice0]

smod0 <- pnorm((-log(tempo0)+mf0)/modelo_A_0$scale)
ei0 <- (-log(smod0))

Kme0 <- survfit(Surv(ei0, censura0)~1, conf.int = F)
te0 <- Kme0$time
ste0 <- Kme0$surv
sexp0 <- exp(-te0)

plot(ste0, sexp0, xlab = "S(ei); Kaplan Meier", ylab = "S(ei): Exponencial")
plot(Kme0,  conf.int = F, xlab = "Residuos de Cox-Senll", ylab = "Curva de sobrevivência")
lines(te0, sexp0, lty=2, col=2)


table(dados_tcc_0$censura, dados_tcc_0$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)
table(dados_tcc_0$censura, dados_tcc_0$`qtd_reprovacoes_CALCULO 1`)
table(dados_tcc_0$censura, dados_tcc_0$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)

##  mudando as variáveis calculo e apc
dados_tcc_0 <- dados_tcc_0 %>%
  mutate(
    reprova_c1 = case_when(
      `qtd_reprovacoes_CALCULO 1` == 0 ~ "0",
      `qtd_reprovacoes_CALCULO 1` == 1 ~ "1",
      `qtd_reprovacoes_CALCULO 1` >= 2 ~ "2+",
      TRUE ~ NA_character_
    ),
    
    reprova_apc = case_when(
      `qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` == 0 ~ "0",
      `qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` >= 1 ~ "1+",
      TRUE ~ NA_character_)
  )




#===================================================================================
## MODELO COM FRAÇÃO DE CURA COM FLEXCURV
#===================================================================================

## MODELO COM FRAÇÃO DE CURA FLEXCURVE
modelo_cura_1 <- flexsurvcure(
  Surv(tempo_sobrevivencia, censura) ~ 1,
  data = dados_tcc_1,
  dist = "weibull",
  mixture = TRUE
); print(modelo_cura_1)


## MODELO COM COVARIÁVEIS

# Variáveis do modelo
variaveis <- c(
  "taxa_reprovacao",
  "idade_ingresso",
  "pandemia", 
  "tempo_sobrevivencia",
  "censura",
  "raca",
  "segundo_grau_tipo_escola",
  "ira" ,
  "materia_verao",
  "genero",
  "reprova_apc",
  "ingresso_1ano"
)

dados_cura_1 <- dados_tcc_1[
  complete.cases(dados_tcc_1[, variaveis]),
]

modelo_cura_1 <- flexsurvcure(
  Surv(tempo_sobrevivencia, censura) ~ 1,
  data = dados_cura_1,
  dist = "weibull",
  mixture = TRUE,
  link = "logistic",
  
  anc = list(
    scale = ~ taxa_reprovacao +
      pandemia +
      #idade_ingresso +
      reprova_apc +
      ingresso_1ano +
      #segundo_grau_tipo_escola +
      materia_verao +
      #raca + 
      genero
  )
); print(modelo_cura_1)

modelo_cura_1 <- flexsurvcure(
  Surv(tempo_sobrevivencia, censura) ~ 1,
  data = dados_cura_1,
  dist = "weibull",
  mixture = TRUE,
  link = "logistic",
  
  anc = list(
    scale = ~ ira +
      pandemia +
      reprova_apc +
      #idade_ingresso +
      ingresso_1ano +
      #segundo_grau_tipo_escola +
      materia_verao +
      #raca + 
      genero
  )
); print(modelo_cura_1)

BIC(modelo_cura_1)


## RESIDUO COM FRAÇÃO DE CURA
res_CS <-coxsnell_flexsurvreg(modelo_cura_1)

evento_CS <- modelo_cura_1$data$Y[, "status"]

km_CS <- survfit(
  Surv(res_CS$est, evento_CS) ~ 1,
  stype = 1,
  ctype = 1
)

plot(km_CS$time,
     km_CS$surv,
     type = "s",
     xlab = "Resíduos de Cox-Snell",
     ylab = "Curva de sobrevivência",
     main = " ",
     lwd = 2)

curve(exp(-x), add = TRUE, col = "red", lwd = 2, lty = 2)




# MODELO NÃO COTISTAS
# Variáveis do modelo
variaveis0 <- c(
  "taxa_reprovacao",
  "idade_ingresso",
  "pandemia", 
  "tempo_sobrevivencia",
  "censura",
  "raca",
  "segundo_grau_tipo_escola",
  "ira" ,
  "materia_verao",
  "genero",
  "reprova_apc",
  "ingresso_1ano"
)

dados_cura_0 <- dados_tcc_0[
  complete.cases(dados_tcc_0[, variaveis0]),
]


modelo_cura_0 <- flexsurvcure(
  Surv(tempo_sobrevivencia, censura) ~ 1,
  data = dados_cura_0,
  dist = "weibull",
  mixture = TRUE,
  link = "logistic",
  anc = list(
    scale = ~ ira+ 
      pandemia +
      idade_ingresso +
      #reprova_apc +
      #ingresso_1ano +
      #segundo_grau_tipo_escola +
      materia_verao 
      #raca + 
      #genero
  )
); print(modelo_cura_0)

BIC(modelo_cura_0)


## RESIDUO COM FRAÇÃO DE CURA NÃO COTISTAS
res_CS0 <-coxsnell_flexsurvreg(modelo_cura_0)

evento_CS0 <- modelo_cura_0$data$Y[, "status"]

km_CS0 <- survfit(
  Surv(res_CS0$est, evento_CS0) ~ 1,
  stype = 1,
  ctype = 1
)

plot(km_CS0$time,
     km_CS0$surv,
     type = "s",
     xlab = "Resíduos de Cox-Snell",
     ylab = "Curva de sobrevivência",
     main = " ",
     lwd = 2)

curve(exp(-x), add = TRUE, col = "red", lwd = 2, lty = 2)












