#=========================================================
## ANÁLISES COM OS BANCOS SEPARADOS, COTAS E NÃO  COTAS
#=========================================================

# ============================================================
# SEPARAÇÃO DA BASE POR SISTEMA DE COTAS
# ============================================================

# Alunos cotistas
dados_tcc_1 <- dados_tcc %>%
  filter(sistema_cotas == "Sim")
dados_tcc_1 <- read_excel("C:/Users/izade/OneDrive/Área de Trabalho/Estatistica graduação/TCC/Dados e análises/dados_tcc_1.xlsx")


# Alunos não cotistas
dados_tcc_0 <- dados_tcc %>%
  filter(sistema_cotas == "Não")
dados_tcc_0 <- read_excel("C:/Users/izade/OneDrive/Área de Trabalho/Estatistica graduação/TCC/Dados e análises/dados_tcc_0.xlsx")


### salvando as bases para a ju
write_xlsx(dados_tcc_1, "dados_tcc_1.xlsx")
write_xlsx(dados_tcc_0, "dados_tcc_0.xlsx")

#==========================================================
#EXPLORATÓRIA SOBREVIVÊNCIA
#==========================================================
########## Analise descritiva ############

##censura cotas
censura_grafico1 <- grafico_colunas(dados_tcc_1, "censura", " ", "Censura")
salvar_grafico(censura_grafico1, "censura1_univariado")

##censura não cotas
censura_grafico0 <- grafico_colunas(dados_tcc_0, "censura", " ", "Censura")
salvar_grafico(censura_grafico0, "censura0_univariado")

### km Geral cotas
km_geral_1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~1,conf.int = T); summary(km_geral_1)
plot(km_geral_1, conf.int = F, mark.time = T, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)

H_km_1 <- -log(km_geral_1$surv)
plot(H_km_1, type = "s")

TTT(dados_tcc_1$tempo_sobrevivencia, col = "#6c1178", lwd = 2.5, grid = TRUE, lty = 2)

### km Geral não cotas
km_geral_0 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~1,conf.int = T); summary(km_geral_0)
plot(km_geral_0, conf.int = F, mark.time = T, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)

H_km_0 <- -log(km_geral_0$surv)
plot(H_km_0, type = "s")

TTT(dados_tcc_0$tempo_sobrevivencia, col = "#6c1178", lwd = 2.5, grid = TRUE, lty = 2)



#__________________________________________________________
## Para cada variável 
#_____________________________________________________________

## Genero cotas
km_genero_1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$genero, conf.int = T); summary(km_genero_1)
plot(km_genero_1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$genero)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_genero_1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$genero, rho = 1); teste_genero_1

## Genero Não cotas
km_genero_0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$genero, conf.int = T); summary(km_genero_0)
plot(km_genero_0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$genero)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_genero_0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$genero, rho = 1); teste_genero_0


## raca cotas
km_raca1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$raca, conf.int = T); summary(km_raca1)
plot(km_raca1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$raca)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_raca1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$raca, rho = 1); teste_raca1

## raca não cotas
km_raca0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$raca, conf.int = T); summary(km_raca0)
plot(km_raca0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$raca)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_raca0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$raca, rho = 1); teste_raca0

## segundo grau tipo de escola cota
km_grau1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$segundo_grau_tipo_escola, conf.int = T); summary(km_grau1)
plot(km_grau1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$segundo_grau_tipo_escola)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_grau1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$segundo_grau_tipo_escola, rho = 1); teste_grau1

## segundo grau tipo de escola não cota
km_grau0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$segundo_grau_tipo_escola, conf.int = T); summary(km_grau0)
plot(km_grau0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$segundo_grau_tipo_escola)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_grau0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$segundo_grau_tipo_escola, rho = 1); teste_grau0


## materia de verao cota
km_verao1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$materia_verao, conf.int = T); summary(km_verao1)
plot(km_verao1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$materia_verao)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_verao1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$materia_verao, rho = 1); teste_verao1

## materia de verao não cota
km_verao0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$materia_verao, conf.int = T); summary(km_verao0)
plot(km_verao0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$materia_verao)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_verao0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$materia_verao, rho = 1); teste_verao0



## APC aprovado cotas
km_apc_aprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, conf.int = T); summary(km_apc_aprov1)
plot(km_apc_aprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_apc_aprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, rho = 1); teste_apc_aprov1

## APC aprovado não cotas
km_apc_aprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, conf.int = T); summary(km_apc_aprov0)
plot(km_apc_aprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_apc_aprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, rho = 1); teste_apc_aprov0


## APC reprovação cotas
km_apc_reprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, conf.int = T); summary(km_apc_reprov1)
plot(km_apc_reprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_apc_reprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, rho = 1); teste_apc_reprov1

## APC reprovação Não cotas
km_apc_reprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, conf.int = T); summary(km_apc_reprov0)
plot(km_apc_reprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_apc_reprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, rho = 1); teste_apc_reprov0


## BANCOS DE DADOS aprovado cotas
km_bd_aprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`aprovado_final_BANCOS DE DADOS`, conf.int = T); summary(km_bd_aprov1)
plot(km_bd_aprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`aprovado_final_BANCOS DE DADOS`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_bd_aprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`aprovado_final_BANCOS DE DADOS`, rho = 1); teste_apc_aprov1

## BANCOS DE DADOS aprovado não cotas
km_bd_aprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`aprovado_final_BANCOS DE DADOS`, conf.int = T); summary(km_bd_aprov0)
plot(km_bd_aprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`aprovado_final_BANCOS DE DADOS`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_bd_aprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`aprovado_final_BANCOS DE DADOS`, rho = 1); teste_apc_aprov0

## Banco de dados reprovação cotas
km_bd_reprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`qtd_reprovacoes_BANCOS DE DADOS`, conf.int = T); summary(km_bd_reprov1)
plot(km_bd_reprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`qtd_reprovacoes_BANCOS DE DADOS`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_bd_reprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`qtd_reprovacoes_BANCOS DE DADOS`, rho = 1); teste_bd_reprov1

## Banco de dados reprovação não cotas
km_bd_reprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`qtd_reprovacoes_BANCOS DE DADOS`, conf.int = T); summary(km_bd_reprov0)
plot(km_bd_reprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`qtd_reprovacoes_BANCOS DE DADOS`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_bd_reprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`qtd_reprovacoes_BANCOS DE DADOS`, rho = 1); teste_bd_reprov0


## ENGENHARIA DE SOFTWARE aprovado cotas
km_es_aprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`aprovado_final_ENGENHARIA DE SOFTWARE`, conf.int = T); summary(km_es_aprov1)
plot(km_es_aprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`aprovado_final_ENGENHARIA DE SOFTWARE`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_es_aprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`aprovado_final_ENGENHARIA DE SOFTWARE`, rho = 1); teste_es_aprov1

## ENGENHARIA DE SOFTWARE aprovado não cotas
km_es_aprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`aprovado_final_ENGENHARIA DE SOFTWARE`, conf.int = T); summary(km_es_aprov0)
plot(km_es_aprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`aprovado_final_ENGENHARIA DE SOFTWARE`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_es_aprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`aprovado_final_ENGENHARIA DE SOFTWARE`, rho = 1); teste_es_aprov0


## ENGENHARIA DE SOFTWARE reprovação cotas
km_es_reprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`qtd_reprovacoes_ENGENHARIA DE SOFTWARE`, conf.int = T); summary(km_es_reprov1)
plot(km_es_reprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`qtd_reprovacoes_ENGENHARIA DE SOFTWARE`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_es_reprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`qtd_reprovacoes_ENGENHARIA DE SOFTWARE`, rho = 1); teste_es_reprov1

## ENGENHARIA DE SOFTWARE reprovação não cotas
km_es_reprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`qtd_reprovacoes_ENGENHARIA DE SOFTWARE`, conf.int = T); summary(km_es_reprov0)
plot(km_es_reprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`qtd_reprovacoes_ENGENHARIA DE SOFTWARE`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_es_reprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`qtd_reprovacoes_ENGENHARIA DE SOFTWARE`, rho = 1); teste_es_reprov0



## SOFTWARE BASICO aprovado cotas
km_sb_aprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`aprovado_final_SOFTWARE BASICO`, conf.int = T); summary(km_sb_aprov1)
plot(km_sb_aprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`aprovado_final_SOFTWARE BASICO`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_sb_aprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`aprovado_final_SOFTWARE BASICO`, rho = 1); teste_sb_aprov1

## SOFTWARE BASICO aprovado não cotas
km_sb_aprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`aprovado_final_SOFTWARE BASICO`, conf.int = T); summary(km_sb_aprov0)
plot(km_sb_aprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`aprovado_final_SOFTWARE BASICO`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_sb_aprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`aprovado_final_SOFTWARE BASICO`, rho = 1); teste_sb_aprov0


## SOFTWARE BASICO reprovação
km_sb_reprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`qtd_reprovacoes_SOFTWARE BASICO`, conf.int = T); summary(km_sb_reprov1)
plot(km_sb_reprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`qtd_reprovacoes_SOFTWARE BASICO`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_sb_reprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`qtd_reprovacoes_SOFTWARE BASICO`, rho = 1); teste_sb_reprov1

## SOFTWARE BASICO reprovação
km_sb_reprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`qtd_reprovacoes_SOFTWARE BASICO`, conf.int = T); summary(km_sb_reprov0)
plot(km_sb_reprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`qtd_reprovacoes_SOFTWARE BASICO`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_sb_reprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`qtd_reprovacoes_SOFTWARE BASICO`, rho = 1); teste_sb_reprov0


## CÁLCULO 1 aprovado cotas
km_c1_aprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`aprovado_final_CALCULO 1`, conf.int = T); summary(km_c1_aprov1)
plot(km_c1_aprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`aprovado_final_CALCULO 1`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_c1_aprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`aprovado_final_CALCULO 1`, rho = 1); teste_c1_aprov1

## CÁLCULO 1 aprovado não cotas
km_c1_aprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`aprovado_final_CALCULO 1`, conf.int = T); summary(km_c1_aprov0)
plot(km_c1_aprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`aprovado_final_CALCULO 1`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_c1_aprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`aprovado_final_CALCULO 1`, rho = 1); teste_c1_aprov0


## CALCULO1 reprovação cotas
km_c1_reprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`qtd_reprovacoes_CALCULO 1`, conf.int = T); summary(km_c1_reprov1)
plot(km_c1_reprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`qtd_reprovacoes_CALCULO 1`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_c1_reprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`qtd_reprovacoes_CALCULO 1`, rho = 1); teste_c1_reprov1

## CALCULO1 reprovação Não cotas
km_c1_reprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`qtd_reprovacoes_CALCULO 1`, conf.int = T); summary(km_c1_reprov0)
plot(km_c1_reprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`qtd_reprovacoes_CALCULO 1`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_c1_reprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`qtd_reprovacoes_CALCULO 1`, rho = 1); teste_c1_reprov0



## COMPILADORES aprovado (todos são aprovados) cota
km_com_aprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$aprovado_final_COMPILADORES, conf.int = T); summary(km_com_aprov1)
plot(km_com_aprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$aprovado_final_COMPILADORES)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_com_aprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$aprovado_final_COMPILADORES, rho = 1); teste_com_aprov1

## COMPILADORES aprovado (todos são aprovados) não cota
km_com_aprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$aprovado_final_COMPILADORES, conf.int = T); summary(km_com_aprov0)
plot(km_com_aprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$aprovado_final_COMPILADORES)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_com_aprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$aprovado_final_COMPILADORES, rho = 1); teste_com_aprov0


## COMPILADPRES reprovação cotas
km_com_reprov1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$`qtd_reprovacoes_COMPILADORES`, conf.int = T); summary(km_com_reprov1)
plot(km_com_reprov1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$`qtd_reprovacoes_COMPILADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_com_reprov1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$`qtd_reprovacoes_COMPILADORES`, rho = 1); teste_com_reprov1

## COMPILADPRES reprovação não cotas
km_com_reprov0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$`qtd_reprovacoes_COMPILADORES`, conf.int = T); summary(km_com_reprov0)
plot(km_com_reprov0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$`qtd_reprovacoes_COMPILADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_com_reprov0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$`qtd_reprovacoes_COMPILADORES`, rho = 1); teste_com_reprov0


## Ingresso após o ensino medio cotas
km_pos_medio1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$ingresso_1ano, conf.int = T); summary(km_pos_medio1)
plot(km_pos_medio1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$ingresso_1ano)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_1ano1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$ingresso_1ano, rho = 1); teste_1ano1

## Ingresso após o ensino medio não cotas
km_pos_medio0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$ingresso_1ano, conf.int = T); summary(km_pos_medio0)
plot(km_pos_medio0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$ingresso_1ano)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_1ano0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$ingresso_1ano, rho = 1); teste_1ano0



## pandemia cotas
km_pandemia1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$pandemia, conf.int = T); summary(km_pandemia1)
plot(km_pandemia1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_1$pandemia)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_pandemia1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$pandemia, rho = 1); teste_pandemia1


## pandemia não cotas
km_pandemia0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$pandemia, conf.int = T); summary(km_pandemia0)
plot(km_pandemia0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc_0$pandemia)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_pandemia0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$pandemia, rho = 1); teste_pandemia0


## cotas_renda cotas
#km_cota_renda1 <- survfit(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~dados_tcc_1$ingresso_cota_1, conf.int = T); summary(km_cota_renda1)
#plot(km_cota_renda1, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
#axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
#legend("bottomleft",
#       legend = levels(as.factor(dados_tcc_1$ingresso_cota_1)),
#       col = cores_tcc,
#       lty = 1,
#       bty = "n",
#       cex = 0.8)
#teste_cota1 <-  survdiff(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ dados_tcc_1$ingresso_cota_1, rho = 1); teste_cota1

## cotas_renda não cotas
#km_cota_renda0 <- survfit(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~dados_tcc_0$ingresso_cota_1, conf.int = T); summary(km_cota_renda0)
#plot(km_cota_renda0, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
#axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
#legend("bottomleft",
#       legend = levels(as.factor(dados_tcc_0$ingresso_cota_1)),
#       col = cores_tcc,
#       lty = 1,
#       bty = "n",
#       cex = 0.8)
#teste_cota0 <-  survdiff(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ dados_tcc_0$ingresso_cota_1, rho = 0); teste_cot0


#==========================================================
#   COMPARAÇÃO ENTRE VARIÁVEIS
#==========================================================
grafico_boxplot <- function(base, variavel, grupo = NULL,
                            titulo = NULL,
                            eixo_x = NULL,
                            eixo_y = NULL,
                            cor = cores_tcc[1]) {
  
  dados_grafico <- base %>%
    ungroup() %>%
    filter(!is.na(.data[[variavel]])) %>%
    mutate(
      valor = .data[[variavel]],
      categoria = if (is.null(grupo)) {
        "Geral"
      } else {
        as.character(.data[[grupo]])
      }
    ) %>%
    filter(!is.na(categoria))
  
  ggplot(
    dados_grafico,
    aes(x = categoria, y = valor)
  ) +
    geom_boxplot(
      fill = cor,
      color = "black",
      alpha = 0.8,
      width = 0.6,
      
      # Outliers: círculos vazios
      outlier.shape = 1,
      outlier.colour = "black",
      outlier.size = 2.5,
      outlier.stroke = 0.7
    ) +
    labs(
      title = titulo,
      x = eixo_x,
      y = eixo_y
    ) +
    tema_tcc()
}


## idade por censura cotas
idade1 <- grafico_boxplot(
  dados_tcc_1,
  "idade_ingresso",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "Idade (anos)"
)
salvar_grafico(idade1, "idade_boxplot1")

## idade por censura não cotas
idade0 <- grafico_boxplot(
  dados_tcc_0,
  "idade_ingresso",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "Idade (anos)"
)
salvar_grafico(idade0, "idade_boxplot0")


## ira por censura cotas
ira1 <- grafico_boxplot(
  dados_tcc_1,
  "ira",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "ira"
)
salvar_grafico(ira1, "ira_boxplot1")

## ira por censura não cotas
ira0 <- grafico_boxplot(
  dados_tcc_0,
  "ira",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "ira"
)
salvar_grafico(ira0, "ira_boxplot0")


## taxa de reprovação por censura cotas
tx_reprovacao1 <- grafico_boxplot(
  dados_tcc_1,
  "total_reprovacoes",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "taxa de reprovação"
)
salvar_grafico(tx_reprovacao1, "tx_reprovacao_boxplot1")

## taxa de reprovação por censura
tx_reprovacao0 <- grafico_boxplot(
  dados_tcc_0,
  "total_reprovacoes",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "taxa de reprovação"
)
salvar_grafico(tx_reprovacao0, "tx_reprovacao_boxplot0")

#==========================================================
#COMPARAÇÃO ENTRE AS CURAVAS PARA COTAS
#==========================================================
####################################### Modelo de regressão weibull #######################################
W_km1 <- survreg(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~1, dist = "weibull"); summary(W_km1)
####################################### Modelo de regressão extremo #######################################
log_logis1 <- survreg(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~1, dist = "loglogistic"); summary(log_logis1)
####################################### Modelo de lognormal #######################################
modelo_lognormal1 <- survreg(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura)~1, dist = "lognormal"); summary(modelo_lognormal1)
####################################### Modelo de Gamaa #######################################
modelo_gamma1 <- flexsurvreg(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ 1, dist = "gamma"); summary(modelo_gamma1)
####################################### Modelo de Gamaa generalizada #######################################
modelo_gengamma1 <- flexsurvreg(Surv(dados_tcc_1$tempo_sobrevivencia, dados_tcc_1$censura) ~ 1, dist = "gengamma"); summary(modelo_gengamma1)


### sobrevivencia da weibull
# Weibull: forma = 1/scala, scala = exp(Intercept)
as.numeric(dados_tcc_1$tempo_sobrevivencia)
t_seq1 <- seq(0, max(dados_tcc_1$tempo_sobrevivencia, na.rm = TRUE)) # primeiro ordenar os tempos
s_weibull1 <- pweibuladesaos_weibull <- pweibull(t_seq1,
                                                shape = 1 / W_km1$scale,
                                                scale = exp(coef(W_km1)),
                                                lower.tail = FALSE)


### sobrevivencia da valor extremo
s_loglogis1 <- pweibuladesaos_weibull <- pweibull(t_seq1,
                                                 shape = 1 / log_logis1$scale,
                                                 scale = exp(coef(log_logis1)),
                                                 lower.tail = FALSE)
### Sobrevivencia lognormal
s_lognormal1 <- pweibuladesaos_lognormal <- pweibull(t_seq1,
                                                    shape = 1 / modelo_lognormal1$scale,
                                                    scale = exp(coef(modelo_lognormal1)),
                                                    lower.tail = FALSE)
### Sobrevivencia gamma
s_gamma1 <- summary(modelo_gamma1, t = t_seq1, type = "survival", se = FALSE)[[1]]$est

### Sobrevivencia gamma generalizada
s_gengamma1 <- summary(modelo_gengamma1, t = t_seq1, type = "survival", se = FALSE)[[1]]$est

plot(km_geral_1,
     col  = "black", lwd = 2,
     xlab = "Tempo (semestres)", ylab = "S(t)",
     main = " ",
     conf.int = FALSE)
lines(t_seq1, s_weibull1,  col = "#F8C304",   lwd = 2, lty = 2)
lines(t_seq1, s_loglogis1,  col = "#6C1178",   lwd = 2, lty = 2)
lines(t_seq1, s_lognormal1,  col = "#0182B0",   lwd = 2, lty = 2)
lines(t_seq1, s_gamma1,  col = "#D95138",   lwd = 2, lty = 2)
lines(t_seq1, s_gengamma1,  col = "#33965F",   lwd = 2, lty = 2)
legend("bottomleft", 
       legend = c( "Kaplan-Meier","Weibull", "Log-logística", "Log-normal", "Gama", "Gama Generalizada"),
       col = c( "black","#F8C304", "#6C1178", "#0182B0", "#D95138", "#33965F"),
       lty = c(1, 1, 1, 1, 1, 1), lwd = 2, bty = "n")


############## ajuste pelo flexsurv
library(flexsurv)
W_flex1   <- flexsurvreg(Surv(tempo_sobrevivencia, censura) ~ 1, data = dados_tcc_1, dist = "weibull")
LL_flex1  <- flexsurvreg(Surv(tempo_sobrevivencia, censura) ~ 1, data = dados_tcc_1, dist = "llogis")
LN_flex1  <- flexsurvreg(Surv(tempo_sobrevivencia, censura) ~ 1, data = dados_tcc_1, dist = "lnorm")

modelos1 <- list(
  "Weibull"           = W_flex1,
  "Log-logística"     = LL_flex1,
  "Log-normal"        = LN_flex1,
  "Gama"              = modelo_gamma1,
  "Gama Generalizada" = modelo_gengamma1
)

n1 <- nrow(dados_tcc_1)

tabela_ajuste1 <- data.frame(
  Modelo     = names(modelos1),
  Parametros = sapply(modelos1, function(m) m$npars),
  logLik     = sapply(modelos1, function(m) as.numeric(logLik(m))),
  AIC        = sapply(modelos1, AIC)
)
tabela_ajuste1$BIC <- -2 * tabela_ajuste1$logLik + tabela_ajuste1$Parametros * log(n1)

tabela_ajuste1 <- tabela_ajuste1[order(tabela_ajuste1$AIC), ]
rownames(tabela_ajuste1) <- NULL
tabela_ajuste1[, -1] <- round(tabela_ajuste1[, -1], 2)
tabela_ajuste1

estat_trv1 <- 2 * (as.numeric(logLik(modelo_gengamma1)) - as.numeric(logLik(W_flex1)))
gl1        <- modelo_gengamma1$npars - W_flex1$npars   # = 1
p_valor1   <- pchisq(estat_trv1, df = gl1, lower.tail = FALSE)

data.frame(Estatistica1 = round(estat_trv1, 3), GL = gl1, p_valor = round(p_valor1, 4))


#==========================================================
#COMPARAÇÃO ENTRE AS CURAVAS PARA NÃO COTAS
#==========================================================
####################################### Modelo de regressão weibull #######################################
W_km0 <- survreg(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~1, dist = "weibull"); summary(W_km0)
####################################### Modelo de regressão extremo #######################################
log_logis0 <- survreg(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~1, dist = "loglogistic"); summary(log_logis0)
####################################### Modelo de lognormal #######################################
modelo_lognormal0 <- survreg(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura)~1, dist = "lognormal"); summary(modelo_lognormal0)
####################################### Modelo de Gamaa #######################################
modelo_gamma0 <- flexsurvreg(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ 1, dist = "gamma"); summary(modelo_gamma0)
####################################### Modelo de Gamaa generalizada #######################################
modelo_gengamma0 <- flexsurvreg(Surv(dados_tcc_0$tempo_sobrevivencia, dados_tcc_0$censura) ~ 1, dist = "gengamma"); summary(modelo_gengamma0)


### sobrevivencia da weibull
# Weibull: forma = 1/scala, scala = exp(Intercept)
as.numeric(dados_tcc_0$tempo_sobrevivencia)
t_seq0 <- seq(0, max(dados_tcc_0$tempo_sobrevivencia, na.rm = TRUE)) # primeiro ordenar os tempos
s_weibull0 <- pweibuladesaos_weibull <- pweibull(t_seq0,
                                                 shape = 1 / W_km0$scale,
                                                 scale = exp(coef(W_km0)),
                                                 lower.tail = FALSE)


### sobrevivencia da valor extremo
s_loglogis0 <- pweibuladesaos_weibull <- pweibull(t_seq0,
                                                  shape = 1 / log_logis0$scale,
                                                  scale = exp(coef(log_logis0)),
                                                  lower.tail = FALSE)
### Sobrevivencia lognormal
s_lognormal0 <- pweibuladesaos_lognormal <- pweibull(t_seq0,
                                                     shape = 1 / modelo_lognormal0$scale,
                                                     scale = exp(coef(modelo_lognormal0)),
                                                     lower.tail = FALSE)
### Sobrevivencia gamma
s_gamma0 <- summary(modelo_gamma0, t = t_seq0, type = "survival", se = FALSE)[[1]]$est

### Sobrevivencia gamma generalizada
s_gengamma0 <- summary(modelo_gengamma0, t = t_seq0, type = "survival", se = FALSE)[[1]]$est

plot(km_geral_0,
     col  = "black", lwd = 2,
     xlab = "Tempo (semestres)", ylab = "S(t)",
     main = " ",
     conf.int = FALSE)
lines(t_seq0, s_weibull0,  col = "#F8C304",   lwd = 2, lty = 2)
lines(t_seq0, s_loglogis0,  col = "#6C1178",   lwd = 2, lty = 2)
lines(t_seq0, s_lognormal0,  col = "#0182B0",   lwd = 2, lty = 2)
lines(t_seq0, s_gamma0,  col = "#D95138",   lwd = 2, lty = 2)
lines(t_seq0, s_gengamma0,  col = "#33965F",   lwd = 2, lty = 2)
legend("bottomleft", 
       legend = c( "Kaplan-Meier","Weibull", "Log-logística", "Log-normal", "Gama", "Gama Generalizada"),
       col = c( "black","#F8C304", "#6C1178", "#0182B0", "#D95138", "#33965F"),
       lty = c(1, 1, 1, 1, 1, 1), lwd = 2, bty = "n")


############## ajuste pelo flexsurv
library(flexsurv)
W_flex0   <- flexsurvreg(Surv(tempo_sobrevivencia, censura) ~ 1, data = dados_tcc_0, dist = "weibull")
LL_flex0  <- flexsurvreg(Surv(tempo_sobrevivencia, censura) ~ 1, data = dados_tcc_0, dist = "llogis")
LN_flex0  <- flexsurvreg(Surv(tempo_sobrevivencia, censura) ~ 1, data = dados_tcc_0, dist = "lnorm")

modelos0 <- list(
  "Weibull"           = W_flex0,
  "Log-logística"     = LL_flex0,
  "Log-normal"        = LN_flex0,
  "Gama"              = modelo_gamma0,
  "Gama Generalizada" = modelo_gengamma0
)

n0 <- nrow(dados_tcc_0)

tabela_ajuste0 <- data.frame(
  Modelo     = names(modelos0),
  Parametros = sapply(modelos0, function(m) m$npars),
  logLik     = sapply(modelos0, function(m) as.numeric(logLik(m))),
  AIC        = sapply(modelos0, AIC)
)
tabela_ajuste0$BIC <- -2 * tabela_ajuste0$logLik + tabela_ajuste0$Parametros * log(n0)

tabela_ajuste0 <- tabela_ajuste0[order(tabela_ajuste0$AIC), ]
rownames(tabela_ajuste0) <- NULL
tabela_ajuste0[, -1] <- round(tabela_ajuste0[, -1], 2)
tabela_ajuste0

estat_trv0 <- 2 * (as.numeric(logLik(modelo_gengamma0)) - as.numeric(logLik(W_flex0)))
gl0        <- modelo_gengamma0$npars - W_flex0$npars   # = 1
p_valor0   <- pchisq(estat_trv0, df = gl0, lower.tail = FALSE)

data.frame(Estatistica0 = round(estat_trv0, 3), GL = gl0, p_valor = round(p_valor0, 4))


#==========================================================================================
## ASSOCIAÇÃO ENTRE AS VARIÁVEIS - VERIFICAÇÃO DE MULTICOLINEARIDADE
#==========================================================================================

# ============================================================
# CORRELAÇÃO DE PEARSON - COTISTAS
# ============================================================

# Selecionar as variáveis quantitativas
variaveis_1 <- dados_tcc_1 %>%
  select(
    idade_ingresso,
    ira,
    taxa_reprovacao,
    `qtd_reprovacoes_CALCULO 1`,
    `qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`,
    `qtd_reprovacoes_BANCOS DE DADOS`,
    `qtd_reprovacoes_SOFTWARE BASICO`,
    `qtd_reprovacoes_ENGENHARIA DE SOFTWARE`
    
  )

# Calcular a matriz de correlação
correlacao_1 <- cor(
  variaveis_1,
  use = "pairwise.complete.obs",
  method = "pearson"
)

# Visualizar os resultados
round(correlacao_1, 3)

# ============================================================
# MATRIZ DE CORRELAÇÃO DE PEARSON - COTISTAS
# ============================================================


# Manter a matriz original
correlacao_1_grafico <- correlacao_1

siglas <- c(
  "Idade", "IRA", "Tx.Reprov.",
  "CAL1", "APC", "BD", "SB", "ES"
)

rownames(correlacao_1_grafico) <- siglas
colnames(correlacao_1_grafico) <- siglas

# Gráfico
corrplot(
  correlacao_1_grafico,
  method = "color",
  type = "full",
  diag = FALSE,
  na.label = " ",
  addCoef.col = "black",
  number.cex = 0.6,
  tl.col = "black",
  tl.cex = 0.7,
  tl.srt = 45,
  col = colorRampPalette(
    c(cores_tcc["roxo"], "white", cores_tcc["amarelo"])
  )(200),
  title = " ",
  mar = c(0, 0, 3, 0)
)

# ============================================================
# CORRELAÇÃO DE PEARSON - NÃO COTISTAS
# ============================================================

# Selecionar as variáveis quantitativas
variaveis_0 <- dados_tcc_0 %>%
  select(
    idade_ingresso,
    ira,
    taxa_reprovacao,
    `qtd_reprovacoes_CALCULO 1`,
    `qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`,
    `qtd_reprovacoes_BANCOS DE DADOS`,
    `qtd_reprovacoes_SOFTWARE BASICO`,
    `qtd_reprovacoes_ENGENHARIA DE SOFTWARE`,
    qtd_reprovacoes_COMPILADORES
    
  )

# Calcular a matriz de correlação
correlacao_0 <- cor(
  variaveis_0,
  use = "pairwise.complete.obs",
  method = "pearson"
)

# Visualizar os resultados
round(correlacao_0, 3)


# ============================================================
# CORRELAÇÃO DE PEARSON - NÃO COTISTAS
# ============================================================

# Selecionar as variáveis quantitativas
variaveis_0 <- dados_tcc_0 %>%
  select(
    idade_ingresso,
    ira,
    taxa_reprovacao,
    `qtd_reprovacoes_CALCULO 1`,
    `qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`,
    `qtd_reprovacoes_BANCOS DE DADOS`,
    `qtd_reprovacoes_SOFTWARE BASICO`,
    `qtd_reprovacoes_ENGENHARIA DE SOFTWARE`
  )

# Calcular a matriz de correlação
correlacao_0 <- cor(
  variaveis_0,
  use = "pairwise.complete.obs",
  method = "pearson"
)

# Visualizar os resultados
round(correlacao_0, 3)


# ============================================================
# MATRIZ DE CORRELAÇÃO DE PEARSON - NÃO COTISTAS
# ============================================================

# Manter a matriz original
correlacao_0_grafico <- correlacao_0

# Siglas das variáveis
siglas <- c(
  "Idade", "IRA", "Tx.Reprov.",
  "CAL1", "APC", "BD", "SB", "ES", "COMP"
)

rownames(correlacao_0_grafico) <- siglas
colnames(correlacao_0_grafico) <- siglas

# Gráfico
corrplot(
  correlacao_0_grafico,
  method = "color",
  type = "full",
  diag = FALSE,
  na.label = " ",
  addCoef.col = "black",
  number.cex = 0.6,
  tl.col = "black",
  tl.cex = 0.7,
  tl.srt = 45,
  col = colorRampPalette(
    c(cores_tcc["roxo"], "white", cores_tcc["amarelo"])
  )(200),
  title = " ",
  mar = c(0, 0, 3, 0)
)

# ============================================================
# GRÁFICO QUE VOU LEVAR PARA O TCC
# ============================================================
# ============================================================
# IRA X TAXA DE REPROVAÇÃO - COTISTAS
# ============================================================

grafico_ira_1 <- ggplot(
  dados_tcc_1,
  aes(x = taxa_reprovacao, y = ira)
) +
  geom_point(
    color = cores_tcc["roxo"],
    alpha = 0.5,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = cores_tcc["amarelo"],
    linewidth = 1.2
  ) +
  labs(
    title = " ",
    x = "Taxa de reprovação",
    y = "IRA"
  ) +
  tema_tcc()

grafico_ira_1

# ============================================================
# IRA X TAXA DE REPROVAÇÃO - NÃO COTISTAS
# ============================================================

grafico_ira_0 <- ggplot(
  dados_tcc_0,
  aes(x = taxa_reprovacao, y = ira)
) +
  geom_point(
    color = cores_tcc["roxo"],
    alpha = 0.5,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = cores_tcc["amarelo"],
    linewidth = 1.2
  ) +
  labs(
    title = " ",
    x = "Taxa de reprovação",
    y = "IRA"
  ) +
  tema_tcc()

grafico_ira_0

# ============================================================
# VARIÁVEIS QUALITATIVAS
# ============================================================

# ============================================================
# CÁLCULO 1 X APC - COTISTAS
# ============================================================

# Tabela de contingência
tab_calc_apc_1 <- table(
  dados_tcc_1$`aprovado_final_CALCULO 1`,
  dados_tcc_1$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`
)

tab_calc_apc_1

# Teste qui-quadrado
teste_calc_apc_1 <- chisq.test(
  tab_calc_apc_1,
  correct = FALSE
)

teste_calc_apc_1

# Frequências esperadas
teste_calc_apc_1$expected

# teste extao de fisher
teste_fisher_1 <- fisher.test(
  tab_calc_apc_1,
  workspace = 2e7
)

teste_fisher_1

# ============================================================
# CÁLCULO 1 X APC - SEM A CATEGORIA MATRICULADO
# ============================================================

tab_calc_apc_1_sem_mat <- table(
  factor(
    dados_tcc_1$`aprovado_final_CALCULO 1`,
    levels = c(0, 1)
  ),
  factor(
    dados_tcc_1$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`,
    levels = c(0, 1)
  )
)

# Tabela de contingência
tab_calc_apc_1_sem_mat

# V de Cramér
DescTools::CramerV(tab_calc_apc_1_sem_mat)

# Teste exato de Fisher
fisher.test(tab_calc_apc_1_sem_mat)

# ============================================================
# CÁLCULO 1 X APC - NÃO COTISTAS
# ============================================================
tab_calc_apc_0_sem_mat <- table(
  factor(
    dados_tcc_0$`aprovado_final_CALCULO 1`,
    levels = c(0, 1)
  ),
  factor(
    dados_tcc_0$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`,
    levels = c(0, 1)
  )
)

# Tabela de contingência
tab_calc_apc_0_sem_mat

# V de Cramér
DescTools::CramerV(tab_calc_apc_0_sem_mat)

# Teste exato de Fisher
fisher.test(tab_calc_apc_0_sem_mat)

# ============================================================
# FUNÇÃO PARA CALCULAR GVIF
# ============================================================
calcular_gvif <- function(base, variaveis) {
  
  dados <- base %>%
    select(all_of(variaveis)) %>%
    mutate(
      across(where(is.character), as.factor),
      across(
        any_of(c(
          "ingresso_1ano",
          "ingresso_cota_1",
          "materia_verao",
          "pandemia"
        )),
        as.factor
      )
    ) %>%
    na.omit() %>%
    droplevels()
  
  # Resposta auxiliar (não interfere no GVIF)
  set.seed(123)
  dados$resposta_aux <- rnorm(nrow(dados))
  
  # Modelo auxiliar
  modelo <- lm(resposta_aux ~ ., data = dados)
  
  # GVIF
  car::vif(modelo)
}

# Cotistas
variaveis_gerais_1 <- c(
  "genero",
  "raca",
  "segundo_grau_tipo_escola",
  "idade_ingresso",
  "ingresso_1ano",
  "ingresso_cota_1",
  "materia_verao",
  "pandemia",
  "ira",
  "taxa_reprovacao"
)

gvif_1 <- calcular_gvif(dados_tcc_1, variaveis_gerais_1)
gvif_1


# Não cotistas
variaveis_gerais_0 <- c(
  "genero",
  "raca",
  "segundo_grau_tipo_escola",
  "idade_ingresso",
  "ingresso_1ano",
  "materia_verao",
  "pandemia",
  "ira",
  "taxa_reprovacao"
)

gvif_0 <- calcular_gvif(dados_tcc_0, variaveis_gerais_0)
gvif_0



# ============================================================
#### MODELAGEM ####
# ============================================================

###### transformação das variávveis ######
# Transformar em fator
dados_tcc_1$pandemia <- as.factor(dados_tcc_1$pandemia)
dados_tcc_0$pandemia <- as.factor(dados_tcc_0$pandemia)

# Transformar em fator
dados_tcc_1$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` <- as.factor(dados_tcc_1$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)
dados_tcc_0$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` <- as.factor(dados_tcc_0$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)

# Transformar em fator
dados_tcc_1$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` <- as.factor(dados_tcc_1$`aprovado_final_CALCULO 1`)
dados_tcc_0$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` <- as.factor(dados_tcc_0$`aprovado_final_CALCULO 1`)


# Transformar em fator
dados_tcc_1$`aprovado_final_BANCOS DE DADOS` <- as.factor(dados_tcc_1$`aprovado_final_BANCOS DE DADOS`)
dados_tcc_0$`aprovado_final_BANCOS DE DADOS` <- as.factor(dados_tcc_0$`aprovado_final_BANCOS DE DADOS`)


# Transformar em fator
dados_tcc_1$ingresso_1ano <- as.factor(dados_tcc_1$ingresso_1ano)
dados_tcc_0$ingresso_1ano <- as.factor(dados_tcc_0$ingresso_1ano)

# Transformar em fator
dados_tcc_1$materia_verao <- as.factor(dados_tcc_1$materia_verao)
dados_tcc_0$materia_verao <- as.factor(dados_tcc_0$materia_verao)



# COTISTAS
dados_tcc_1 <- dados_tcc_1 %>%
  mutate(
    genero = as.factor(genero),
    raca = as.factor(raca),
    segundo_grau_tipo_escola = as.factor(segundo_grau_tipo_escola),
    ingresso_1ano = as.factor(ingresso_1ano),
    ingresso_cota_1 = as.factor(ingresso_cota_1),
    materia_verao = as.factor(materia_verao),
    pandemia = as.factor(pandemia),
    across(starts_with("aprovado_final_"), as.factor)
  )


# NÃO COTISTAS
dados_tcc_0 <- dados_tcc_0 %>%
  mutate(
    genero = as.factor(genero),
    raca = as.factor(raca),
    segundo_grau_tipo_escola = as.factor(segundo_grau_tipo_escola),
    ingresso_1ano = as.factor(ingresso_1ano),
    materia_verao = as.factor(materia_verao),
    pandemia = as.factor(pandemia),
    across(starts_with("aprovado_final_"), as.factor)
  )



str(dados_tcc_1$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)
str(dados_tcc_0$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)
str(dados_tcc_1)

### GENERO Cotistas
modelo_genero_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ genero, data = dados_tcc_1, dist = "weibull"); summary(modelo_genero_1)

### GENERO Não Cotistas
modelo_genero_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ genero, data = dados_tcc_0, dist = "weibull"); summary(modelo_genero_0)

## Para os dois grupas a variáel genero não se mostrou relevante para entrar no modelo, nenhum dos seus p-valores foi significante

### RAÇA Cotistas
modelo_raca_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ raca, data = dados_tcc_1, dist = "weibull"); summary(modelo_raca_1)

### RAÇA Não Cotistas
modelo_raca_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ raca, data = dados_tcc_0, dist = "weibull"); summary(modelo_raca_0)

## assim como o genero os p-valores não foram significativos, ou sej atambém não é uma variável muito indicada para o modelo incial

### escola Cotistas
modelo_escola_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ segundo_grau_tipo_escola, data = dados_tcc_1, dist = "weibull"); summary(modelo_escola_1)

### escola Não Cotistas
modelo_escola_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ segundo_grau_tipo_escola, data = dados_tcc_0, dist = "weibull"); summary(modelo_escola_0)

## entre a escola a variável se mostrou mais interessante pata esntrar no modelo, mas ainda sim com um p-valpr alto

### verao Cotistas
modelo_verao_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ materia_verao, data = dados_tcc_1, dist = "weibull"); summary(modelo_verao_1)

### verao Não Cotistas
modelo_verao_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ materia_verao, data = dados_tcc_0, dist = "weibull"); summary(modelo_verao_0)

## no verão entre os não cotistas foi bem significatico entre os não cotistas entre os cotistas não foi garbdemente significativo

### 1 ano Cotistas
modelo_1ano_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ ingresso_1ano, data = dados_tcc_1, dist = "weibull"); summary(modelo_1ano_1)

### 1 ano Não Cotistas
modelo_1ano_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ ingresso_1ano, data = dados_tcc_0, dist = "weibull"); summary(modelo_1ano_0)

## entre o ano após o ensino médio os cotistas foi significativo mas os não cotistas não foi tão significativo

### pandemia Cotistas
modelo_pandemia_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ pandemia, data = dados_tcc_1, dist = "weibull"); summary(modelo_pandemia_1)

### pandemia Não Cotistas
modelo_pandemia_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ pandemia, data = dados_tcc_0, dist = "weibull"); summary(modelo_pandemia_0)

## entre a pandemia o p-valor não foi tão significativo mas eu acho que é uma variável valida passar 

### idade Cotistas
modelo_idade_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ idade_ingresso, data = dados_tcc_1, dist = "weibull"); summary(modelo_idade_1)

### idade Não Cotistas
modelo_idade_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ idade_ingresso, data = dados_tcc_0, dist = "weibull"); summary(modelo_idade_0)

## para a variável idade os dois deram significativos uma otima variavel para o modelo

### Ira Cotistas
modelo_ira_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ ira, data = dados_tcc_1, dist = "weibull"); summary(modelo_ira_1)

### Ira Não Cotistas
modelo_ira_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ ira, data = dados_tcc_0, dist = "weibull"); summary(modelo_ira_0)

## aqui também as duas deram significativo

### taxa de reprovação Cotistas
modelo_reprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ taxa_reprovacao, data = dados_tcc_1, dist = "weibull"); summary(modelo_reprov_1)

### Taxa de reprovação Não Cotistas
modelo_reprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ taxa_reprovacao, data = dados_tcc_0, dist = "weibull"); summary(modelo_reprov_0)

## aqui para os cotiistas deu signoficativo e para os não cotistas deu um p valor baixo mas ainda não sifnificativo 

### APC aprov Cotistas
modelo_apc_aprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, data = dados_tcc_1, dist = "weibull"); summary(modelo_apc_aprov_1)

### APC aprov Não Cotistas
modelo_apc_aprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, data = dados_tcc_0, dist = "weibull"); summary(modelo_apc_aprov_0)

## os dois deram sifnificativos

### APC reprov Cotistas
modelo_apc_reprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, data = dados_tcc_1, dist = "weibull"); summary(modelo_apc_reprov_1)

### APC reprov Não Cotistas
modelo_apc_reprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, data = dados_tcc_0, dist = "weibull"); summary(modelo_apc_reprov_0)

## não deram significativos mas o p-valor deu baixo

### C1 aprov Cotistas
modelo_c1_aprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `aprovado_final_CALCULO 1`, data = dados_tcc_1, dist = "weibull"); summary(modelo_c1_aprov_1)

### C1 aprov Não Cotistas
modelo_c1_aprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `aprovado_final_CALCULO 1`, data = dados_tcc_0, dist = "weibull"); summary(modelo_c1_aprov_0)

## para is cotistas deu significarivo mas para os não cotistas não deu 

### C1 reprov Cotistas
modelo_c1_reprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `qtd_reprovacoes_CALCULO 1`, data = dados_tcc_1, dist = "weibull"); summary(modelo_c1_reprov_1)

### C1 reprov Não Cotistas
modelo_c1_reprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `qtd_reprovacoes_CALCULO 1`, data = dados_tcc_0, dist = "weibull"); summary(modelo_c1_reprov_0)

## o cotista deu não signifiicativo e os não cotistas deu significativo

### BD aprov Cotistas
modelo_bd_aprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `aprovado_final_BANCOS DE DADOS`, data = dados_tcc_1, dist = "weibull"); summary(modelo_bd_aprov_1)

### BD aprov Não Cotistas
modelo_bd_aprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `aprovado_final_BANCOS DE DADOS`, data = dados_tcc_0, dist = "weibull"); summary(modelo_bd_aprov_0)

## não significativo nos dois

### BD reprov Cotistas
modelo_bd_reprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `qtd_reprovacoes_BANCOS DE DADOS`, data = dados_tcc_1, dist = "weibull"); summary(modelo_bd_reprov_1)

### BD reprov Não Cotistas
modelo_bd_reprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `qtd_reprovacoes_BANCOS DE DADOS`, data = dados_tcc_0, dist = "weibull"); summary(modelo_bd_reprov_0)

## significativo nos cotistas mas nos não cotistas deu não significativo 

### SB aprov Cotistas
modelo_sb_aprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `aprovado_final_SOFTWARE BASICO`, data = dados_tcc_1, dist = "weibull"); summary(modelo_sb_aprov_1)

### SB aprov Não Cotistas
modelo_sb_aprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `aprovado_final_SOFTWARE BASICO`, data = dados_tcc_0, dist = "weibull"); summary(modelo_sb_aprov_0)

## deu não significativo nos dois

### SB reprov Cotistas
modelo_sb_reprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `qtd_reprovacoes_SOFTWARE BASICO`, data = dados_tcc_1, dist = "weibull"); summary(modelo_sb_reprov_1)

### SB reprov Não Cotistas
modelo_sb_reprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `qtd_reprovacoes_SOFTWARE BASICO`, data = dados_tcc_0, dist = "weibull"); summary(modelo_sb_reprov_0)

## deu não significativo nos dois também

### ES aprov Cotistas
modelo_es_aprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `aprovado_final_ENGENHARIA DE SOFTWARE`, data = dados_tcc_1, dist = "weibull"); summary(modelo_es_aprov_1)

### ES aprov Não Cotistas
modelo_es_aprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `aprovado_final_ENGENHARIA DE SOFTWARE`, data = dados_tcc_0, dist = "weibull"); summary(modelo_es_aprov_0)

## não significativo nos dois

### ES reprov Cotistas
modelo_es_reprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `qtd_reprovacoes_ENGENHARIA DE SOFTWARE`, data = dados_tcc_1, dist = "weibull"); summary(modelo_es_reprov_1)

### ES reprov Não Cotistas
modelo_es_reprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ `qtd_reprovacoes_ENGENHARIA DE SOFTWARE`, data = dados_tcc_0, dist = "weibull"); summary(modelo_es_reprov_0)

## não significativo nos dois também

### COM aprov Cotistas
modelo_com_aprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ aprovado_final_COMPILADORES, data = dados_tcc_1, dist = "weibull"); summary(modelo_com_aprov_1)

### COM aprov Não Cotistas
modelo_com_aprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ aprovado_final_COMPILADORES, data = dados_tcc_0, dist = "weibull"); summary(modelo_com_aprov_0)

## não siginicativo nos dois

### COM reprov Cotistas
modelo_com_reprov_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ aprovado_final_COMPILADORES, data = dados_tcc_1, dist = "weibull"); summary(modelo_com_reprov_1)

### COM reprov Não Cotistas
modelo_com_reprov_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ aprovado_final_COMPILADORES, data = dados_tcc_0, dist = "weibull"); summary(modelo_com_reprov_0)

## não siginicativo também

### variavel cota Não Cotistas
#modelo_cota_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ ingresso_cota_1, data = dados_tcc_0, dist = "weibull"); summary(modelo_cota_0)



# Reajustar - Cotistas
modelo_pandemia_1 <- survreg(Surv(tempo_sobrevivencia, censura) ~ pandemia, data = dados_tcc_1, dist = "weibull"); summary(modelo_pandemia_1)

# Reajustar - Não cotistas
modelo_pandemia_0 <- survreg(Surv(tempo_sobrevivencia, censura) ~ pandemia, data = dados_tcc_0, dist = "weibull"); summary(modelo_pandemia_0)

#===========================================================================================================
## MODELOS CANDIDATOS
#===========================================================================================================

## COTISTAS
modelo_A_1 <- survreg(
  Surv(tempo_sobrevivencia, censura) ~
    idade_ingresso +
    raca +
    segundo_grau_tipo_escola +
    ingresso_1ano +
    ira +
    materia_verao +
    pandemia +
    genero +
    #`aprovado_final_BANCOS DE DADOS` +
    `aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` +
    `qtd_reprovacoes_CALCULO 1`,
  data = dados_tcc_1,
  dist = "weibull"); summary(modelo_A_1)

## modelo B sem bancos de dados
modelo_B_1 <- update(
  modelo_A_1,
  . ~ . - `aprovado_final_BANCOS DE DADOS`); summary(modelo_B_1)

## modelo c sem pandemia
modelo_C_1 <- update(
  modelo_B_1,
  . ~ . - pandemia); summary(modelo_C_1)


# Recuperar a amostra utilizada no Modelo C
dados_C <- model.frame(modelo_C_1)

# Adicionar o indicador de evasão
dados_C$evento <- modelo_C_1$y[, "status"]

# Conferir evasões por raça
table(
  dados_C$raca,
  dados_C$evento
)

table(
  dados_C$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`,
  dados_C$evento,
  useNA = "ifany"
)


## modelo D sem APC
modelo_D_1 <- update(
  modelo_C_1,
  . ~ . -
    `aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`); summary(modelo_D_1)

## modelo E sem raça
modelo_E_1 <- update(
  modelo_D_1,
  . ~ . - raca ); summary(modelo_E_1)

# Teste da razão de verossimilhanças
anova(modelo_E_1, modelo_D_1)

# Critério de informação de Akaike
AIC(modelo_D_1, modelo_E_1)

# Critério de informação bayesiano
BIC(modelo_D_1, modelo_E_1)

# Modelo F sem genero - cotistas
modelo_F_1 <- update(
  modelo_E_1,
  . ~ . - genero); summary(modelo_F_1)

anova(modelo_F_1, modelo_E_1)

AIC(modelo_E_1, modelo_F_1)

BIC(modelo_E_1, modelo_F_1)


# Modelo G sme idedae de ingresso - cotistas
modelo_G_1 <- update(
  modelo_F_1,
  . ~ . - idade_ingresso); summary(modelo_G_1)

anova(modelo_G_1, modelo_F_1)

AIC(modelo_F_1, modelo_G_1)

BIC(modelo_F_1, modelo_G_1)

# Modelo H ingresso 1 ano — cotistas
modelo_H_1 <- update(
  modelo_G_1,
  . ~ . - ingresso_1ano); summary(modelo_H_1)

# Recuperar exatamente os estudantes do Modelo G
dados_comparacao <- dados_tcc_1[
  rownames(model.frame(modelo_G_1)),
  ,
  drop = FALSE
]

# Ajustar H na amostra do G
modelo_H_comp <- update(
  modelo_H_1,
  data = dados_comparacao
)

# Confirmar o tamanho da amostra
nobs(modelo_G_1)
nobs(modelo_H_comp)

# Comparações
anova(modelo_H_comp, modelo_G_1)

AIC(modelo_G_1, modelo_H_comp)

BIC(modelo_G_1, modelo_H_comp)


# Modelo I tipo escola — cotistas
modelo_I_1 <- update(
  modelo_H_1,
  . ~ . - segundo_grau_tipo_escola); summary(modelo_I_1)

anova(modelo_I_1, modelo_H_1)

AIC(modelo_H_1, modelo_I_1)

BIC(modelo_H_1, modelo_I_1)

## modelo J sem calculo 1
modelo_J_1 <- update(
  modelo_I_1,
  . ~ . - `qtd_reprovacoes_CALCULO 1`); summary(modelo_J_1)

dados_comp_I <- dados_tcc_1[
  rownames(model.frame(modelo_I_1)),
  ,
  drop = FALSE
]

modelo_J_comp <- update(
  modelo_J_1,
  data = dados_comp_I
)

anova(modelo_J_comp, modelo_I_1)

AIC(modelo_I_1, modelo_J_comp)

BIC(modelo_I_1, modelo_J_comp)


# Modelo K sem materia de verao — cotistas
modelo_K_1 <- update(
  modelo_J_1,
  . ~ . - materia_verao
); summary(modelo_K_1)

# Comparação entre J e K
anova(modelo_K_1, modelo_J_1)

AIC(modelo_J_1, modelo_K_1)

BIC(modelo_J_1, modelo_K_1)

### modelo teste meu COTISTAS
modelo_L_1 <- survreg(
  Surv(tempo_sobrevivencia, censura) ~
    idade_ingresso +
    raca +
    segundo_grau_tipo_escola +
    ingresso_1ano +
    ira +
    materia_verao +
    pandemia +
    genero +
    `aprovado_final_BANCOS DE DADOS` +
    `aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES` +
    `qtd_reprovacoes_CALCULO 1`,
  data = dados_tcc_1,
  dist = "weibull"); summary(modelo_L_1)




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


table(dados_tcc_0$aprovado_final_COMPILADORES, dados_tcc_0$censura)


version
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
plot(Kme1,  conf.int = F, xlab = "residuos de cox senll", ylab = "sobrevivencia")
lines(te1, sexp1, lty=2, col=2)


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
plot(Kme0,  conf.int = F, xlab = "residuos de cox senll", ylab = "sobrevivencia")
lines(te0, sexp0, lty=2, col=2)







