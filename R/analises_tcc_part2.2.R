
# ============================================================
# TCC - ANÁLISE DE SOBREVIVÊNCIA DA EVASÃO
# Curso: Ciência da Computação - UnB
# Objetivo: Preparação e tratamento da base de dados
# ============================================================


# ============================================================
# ETAPA 1 - PREPARAÇÃO E SELEÇÃO DA POPULAÇÃO
# ============================================================

# 1.1 Pacotes utilizados
library(readxl)
library(dplyr)
library(AdequacyModel)
library(survival)
library(flexsurv)
library(tidyr)
library(lubridate)
library(ggplot2)
library(patchwork)
library(stringr)
library(writexl)
library(corrplot)
library(DescTools)
library(corrplot)
library(car)
#install.packages("flexsurvcure")
library(flexsurvcure)

# ============================================================
# ORGANIZAÇÃO DO DIRETÓRIO
# ============================================================

# Verificar o diretório de trabalho atual
setwd("C:/Users/izade/OneDrive/Área de Trabalho/Estatistica graduação/TCC/Dados e análises")
# Criar uma pasta exclusiva para os gráficos
#dir.create("graficos_tcc", showWarnings = FALSE)

# Definir o caminho dos gráficos
pasta_graficos <- file.path(getwd(), "graficos_tcc")

# Conferir o caminho completo
pasta_graficos


################ Dados ####################
dados <- read_excel("C:/Users/izade/OneDrive/Área de Trabalho/Estatistica graduação/TCC/Dados e análises/sigaa_30_Setembro_2023/sigaa_30_Setembro_2023.xlsx")
#View(dados)

# 1.2 Seleção da população de interesse
# Alunos de Ciência da Computação que ingressaram
# a partir do primeiro semestre de 2013.
dados_1 <- dados %>%
  filter(
    curso == "CIÊNCIA DA COMPUTAÇÃO",
    periodo_ingressou_curso > 20122
  )


# 1.3 Dimensão da base selecionada
dados_1 %>%
  summarise(
    total_registros = n(),
    total_ids = n_distinct(Id_pessoa),
    total_alunos = n_distinct(Aluno),
    periodos_ingresso = n_distinct(
      periodo_ingressou_curso
    )
  )



# ============================================================
# ETAPA 2 - ANÁLISE EXPLORATÓRIA E CONSISTÊNCIA
# ============================================================

# 2.1 Verificação dos ingressos e saídas por aluno
verifica_ingressos <- dados_1 %>%
  group_by(Id_pessoa) %>%
  summarise(
    n_ingressos = n_distinct(
      periodo_ingressou_curso,
      na.rm = TRUE
    ),
    
    n_saidas = n_distinct(
      periodo_saida_curso,
      na.rm = TRUE
    ),
    
    n_formas_saida = n_distinct(
      forma_saida_curso,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )


# 2.2 Identificação de inconsistências
verifica_ingressos %>%
  summarise(
    multiplos_ingressos = sum(n_ingressos > 1),
    multiplas_saidas = sum(n_saidas > 1),
    multiplas_formas_saida =
      sum(n_formas_saida > 1)
  )


# 2.3 Distribuição das formas de saída
dados_1 %>%
  count(forma_saida_curso, sort = TRUE)


# 2.4 Registros inteiramente duplicados
nrow(dados_1) - nrow(distinct(dados_1))


# 2.5 Registros repetidos por aluno,
# disciplina e período
dados_1 %>%
  count(
    Id_pessoa,
    codigo_disciplina,
    periodo_cursou_disciplina
  ) %>%
  filter(n > 1) %>%
  count(n, name = "quantidade_grupos")


# 2.6 Identificação dos alunos com
# diferentes períodos de saída
alunos_saidas_divergentes <- dados_1 %>%
  group_by(Id_pessoa) %>%
  filter(
    n_distinct(
      periodo_saida_curso,
      na.rm = TRUE
    ) > 1
  ) %>%
  ungroup()


# 2.7 Resumo desses alunos
resumo_saidas <- alunos_saidas_divergentes %>%
  group_by(Id_pessoa, Aluno) %>%
  summarise(
    ingresso = paste(
      sort(unique(periodo_ingressou_curso)),
      collapse = ", "
    ),
    
    saidas = paste(
      sort(unique(periodo_saida_curso)),
      collapse = ", "
    ),
    
    forma_saida = paste(
      unique(forma_saida_curso),
      collapse = ", "
    ),
    
    quantidade_registros = n(),
    
    .groups = "drop"
  )

print(resumo_saidas, n = Inf)


# 2.8 Períodos de saída por situação acadêmica
dados_1 %>%
  group_by(forma_saida_curso) %>%
  summarise(
    n_alunos = n_distinct(Id_pessoa),
    
    periodos_saida = paste(
      sort(unique(
        as.character(periodo_saida_curso[
          !is.na(periodo_saida_curso)
        ])
      )),
      collapse = ", "
    ),
    
    .groups = "drop"
  )



# ============================================================
# ETAPA 3 - PADRONIZAÇÃO DO HISTÓRICO ACADÊMICO
# ============================================================

# Criar o histórico tratado mantendo dados_1 intacto
historico <- dados_1 %>%
  mutate(
    
    # 3.1 Padronização de Cálculo 1
    nome_disciplina_1 = case_when(
      codigo_disciplina %in% c(
        "MAT0025",
        "MAT0024",
        "MAT0137"
      ) ~ "CALCULO 1",
      
      nome_disciplina %in% c(
        "CÁLCULO 1",
        "CALCULO 1",
        "CÁLCULO 1 - SEMIPRESENCIAL"
      ) ~ "CALCULO 1",
      
      TRUE ~ nome_disciplina
    ),
    
    # 3.2 Padronização das menções
    # CC = Créditos Concedidos
    # MAT = Matriculado
    
    mencao_disciplina = case_when(
      is.na(mencao_disciplina) &
        str_detect(
          modalidade_disciplina,
          regex(
            "Créditos Concedidos",
            ignore_case = TRUE
          )
        ) ~ "CC",
      
      modalidade_disciplina %in% c(
        "OBR - Matriculado",
        "OPT - Matriculado"
      ) ~ "MAT",
      
      TRUE ~ mencao_disciplina
    ),
    
    # 3.3 Indicador de situação acadêmica
    # 0 = Aprovado ou créditos concedidos
    # 1 = Reprovado
    # 2 = Matriculado
    # NA = Sem resultado classificável
    
    aprovado = case_when(
      mencao_disciplina %in% c(
        "SS", "MS", "MM", "CC"
      ) ~ 0L,
      
      mencao_disciplina %in% c(
        "MI", "II", "SR"
      ) ~ 1L,
      
      mencao_disciplina == "MAT" ~ 2L,
      
      TRUE ~ NA_integer_
    )
  )

# ============================================================
# 3.4 VERIFICAÇÕES APÓS PADRONIZAÇÃO
# ============================================================
# Conferir se nenhuma linha foi perdida
stopifnot(nrow(historico) == nrow(dados_1))

# Distribuição das menções
historico %>%
  count(mencao_disciplina, sort = TRUE)


# Resumo geral das menções e disciplinas
historico %>%
  summarise(
    total_registros = n(),
    total_alunos = n_distinct(Id_pessoa),
    
    total_disciplinas = n_distinct(
      codigo_disciplina
    ),
    
    aprovados = sum(
      aprovado == 1, na.rm = TRUE
    ),
    
    reprovados = sum(
      aprovado == 0, na.rm = TRUE
    ),
    
    matriculados = sum(
      mencao_disciplina == "MAT",
      na.rm = TRUE
    ),
    
    creditos_concedidos = sum(
      mencao_disciplina == "CC",
      na.rm = TRUE
    )
  )



# ============================================================
# ETAPA 4 - IDENTIFICAÇÃO DOS POSSÍVEIS GÊMEOS
# ============================================================

# 4.1 Criar perfil por identificador
# Uma linha por Id_pessoa
perfis <- historico %>%
  group_by(Id_pessoa) %>%
  summarise(
    across(
      everything(),
      ~ first(.x)
    ),
    .groups = "drop"
  )


# 4.2 Identificar possíveis gêmeos
# Critérios iniciais:
# - Mesmo nascimento
# - Mesmo gênero
# - Mesmo período de ingresso
# - Identificadores diferentes
possiveis_gemeos <- perfis %>%
  filter(
    !is.na(nascimento),
    !is.na(genero),
    !is.na(periodo_ingressou_curso)
  ) %>%
  group_by(
    nascimento,
    genero,
    periodo_ingressou_curso
  ) %>%
  filter(
    n_distinct(Id_pessoa) > 1
  ) %>%
  ungroup() %>%
  arrange(
    nascimento,
    periodo_ingressou_curso,
    Id_pessoa
  )


# 4.3 Resumo dos possíveis gêmeos
possiveis_gemeos %>%
  summarise(
    ids_suspeitos = n_distinct(Id_pessoa),
    
    grupos_suspeitos = nrow(
      distinct(
        possiveis_gemeos,
        nascimento,
        genero,
        periodo_ingressou_curso
      )
    )
  )


# 4.4 Preparar planilha de revisão manual
revisao_para_excel <- possiveis_gemeos %>%
  mutate(
    decisao = NA_character_,
    id_manter = NA_real_,
    justificativa = NA_character_
  )


# 4.5 Histórico completo dos candidatos
historico_suspeitos <- historico %>%
  semi_join(
    possiveis_gemeos,
    by = "Id_pessoa"
  ) %>%
  arrange(
    Id_pessoa,
    periodo_cursou_disciplina
  )


# 4.6 EXPORTAÇÃO (executada na revisão inicial)
write_xlsx(
  list(
    Revisao = revisao_gemeos,
    Historico_Completo = historico_suspeitos
  ),
  "revisao_gemeos_tcc.xlsx"
)



# ============================================================
# ETAPA 5 - TRATAMENTO DOS GÊMEOS
# ============================================================

# 5.1 Importar a planilha revisada manualmente
caminho_revisao <- paste0(
  "C:/Users/izade/OneDrive/Área de Trabalho/",
  "Estatistica graduação/TCC/Dados e análises/",
  "revisao_gemeos_tcc_1.xlsx"
)

revisao_gemeos <- read_excel(
  caminho_revisao,
  sheet = "Revisao"
)


# 5.2 Padronizar as decisões
revisao_gemeos <- revisao_gemeos %>%
  mutate(
    decisao = str_to_upper(
      str_trim(decisao)
    )
  )


# 5.3 Conferir as decisões registradas
revisao_gemeos %>%
  count(decisao, sort = TRUE)


# 5.4 Identificar os IDs marcados para exclusão
ids_excluir <- revisao_gemeos %>%
  filter(decisao == "EXCLUIR") %>%
  pull(Id_pessoa) %>%
  unique()


# ============================================================
# 5.5 VALIDAÇÃO ANTES DA EXCLUSÃO
# ============================================================
# Verificar decisões diferentes para o mesmo ID
conflitos <- revisao_gemeos %>%
  group_by(Id_pessoa) %>%
  summarise(
    n_decisoes = n_distinct(
      decisao, na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  filter(n_decisoes > 1)


# Verificar IDs que não existem no histórico
ids_inexistentes <- setdiff(
  ids_excluir,
  historico$Id_pessoa
)


# Verificar se todos os IDs possuem decisão válida
decisoes_invalidas <- revisao_gemeos %>%
  filter(
    is.na(decisao) |
      !decisao %in% c("MANTER", "EXCLUIR")
  )


# Interromper execução se houver inconsistências
stopifnot(
  nrow(conflitos) == 0,
  length(ids_inexistentes) == 0,
  nrow(decisoes_invalidas) == 0,
  !anyNA(revisao_gemeos$Id_pessoa)
)


# 5.6 Quantificar as exclusões previstas
historico %>%
  summarise(
    alunos_antes = n_distinct(Id_pessoa),
    registros_antes = n(),
    
    alunos_excluir = n_distinct(
      Id_pessoa[Id_pessoa %in% ids_excluir]
    ),
    
    registros_excluir = sum(
      Id_pessoa %in% ids_excluir
    )
  )


# ============================================================
# 5.7 APLICAR AS EXCLUSÕES
# ============================================================

# Preservar histórico anterior à limpeza
historico_antes_gemeos <- historico

# Retirar somente os identificadores
# marcados como EXCLUIR
historico <- historico %>%
  filter(
    !Id_pessoa %in% ids_excluir
  )


# ============================================================
# 5.8 VALIDAÇÃO APÓS A EXCLUSÃO
# ============================================================
historico %>%
  summarise(
    total_registros = n(),
    total_alunos = n_distinct(Id_pessoa),
    
    ids_excluidos_restantes = sum(
      Id_pessoa %in% ids_excluir
    )
  )


# Conferir a redução esperada da base
stopifnot(
  n_distinct(historico$Id_pessoa) ==
    n_distinct(
      historico_antes_gemeos$Id_pessoa
    ) - length(ids_excluir),
  
  !any(
    historico$Id_pessoa %in% ids_excluir
  )
)



# ============================================================
# ETAPA 6 - LIMPEZA DO HISTÓRICO GERAL
# ============================================================
# Preservar versão após excluir os gêmeos
historico_antes_duplicatas <- historico

# Identificar uma ocorrência acadêmica pela combinação:
# aluno + código + período + menção + modalidade
historico <- historico %>%
  distinct(
    Id_pessoa,
    codigo_disciplina,
    periodo_cursou_disciplina,
    mencao_disciplina,
    modalidade_disciplina,
    .keep_all = TRUE
  )

# Verificação
historico %>%
  summarise(
    total_registros = n(),
    total_alunos = n_distinct(Id_pessoa)
  )


# ============================================================
# ETAPA 7 - TAXA GERAL DE REPROVAÇÃO
# ============================================================
historico <- historico %>%
  group_by(Id_pessoa) %>%
  mutate(
    total_mencoes = sum(
      mencao_disciplina %in% c(
        "SS", "MS", "MM",
        "MI", "II", "SR", "CC"
      )
    ),
    
    total_reprovacoes = sum(
      mencao_disciplina %in% c("MI", "II", "SR")
    ),
    
    taxa_reprovacao = if_else(
      total_mencoes > 0,
      total_reprovacoes / total_mencoes,
      NA_real_
    )
  ) %>%
  ungroup()

# ============================================================
# ETAPA 8 - MATÉRIA DE VERÃO
# ============================================================
# 1 = Cursou pelo menos uma disciplina no período de verão
# 0 = Não cursou nenhuma disciplina no período de verão
historico <- historico %>%
  group_by(Id_pessoa) %>%
  mutate(
    materia_verao = as.integer(
      any(
        !is.na(periodo_cursou_disciplina) &
          periodo_cursou_disciplina %% 10 == 0 &
          modalidade_disciplina %in% c(
            "OBR - Cursada",
            "OPT - Cursada"
          )
      )
    )
  ) %>%
  ungroup()

# ============================================================
# ETAPA 9 - SELEÇÃO DAS DISCIPLINAS
# ============================================================
# Definir as seis disciplinas de interesse
disciplinas <- c(
  "CALCULO 1",
  "ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES",
  "BANCOS DE DADOS",
  "SOFTWARE BASICO",
  "COMPILADORES",
  "ENGENHARIA DE SOFTWARE"
)

# Selecionar as disciplinas no histórico já tratado
dados_disciplinas <- historico %>%
  filter(nome_disciplina_1 %in% disciplinas)

# Quantidade de registros e alunos por disciplina
dados_disciplinas %>%
  group_by(nome_disciplina_1) %>%
  summarise(
    total_alunos = n_distinct(Id_pessoa),
    total_registros = n(),
    .groups = "drop"
  ) %>%
  arrange(nome_disciplina_1)

# Resumo geral
dados_disciplinas %>%
  summarise(
    total_registros = n(),
    total_alunos = n_distinct(Id_pessoa),
    total_disciplinas = n_distinct(nome_disciplina_1)
  )

# ============================================================
# ETAPA 10 - VARIÁVEIS DAS DISCIPLINAS SELECIONADAS
# ============================================================
dados_disciplinas <- dados_disciplinas %>%
  group_by(Id_pessoa, nome_disciplina_1) %>%
  mutate(
    
    # Número de tentativas com menção final
    # Não considera CC nem MAT
    tentativas = sum(
      mencao_disciplina %in% c(
        "SS", "MS", "MM", "MI", "II", "SR"
      )
    ),
    
    # Número de reprovações
    qtd_reprovacoes = sum(
      mencao_disciplina %in% c("MI", "II", "SR")
    ),
    
    # Situação acadêmica na disciplina
    aprovado_final = case_when(
      
      # Aprovado em algum momento
      any(mencao_disciplina %in% c(
        "SS", "MS", "MM", "CC"
      )) ~ 0L,
      
      # Reprovado, sem aprovação
      any(mencao_disciplina %in% c(
        "MI", "II", "SR"
      )) ~ 1L,
      
      # Matriculado, sem resultado anterior
      any(mencao_disciplina == "MAT") ~ 2L,
      
      TRUE ~ NA_integer_
    )
    
  ) %>%
  ungroup()

# ============================================================
# ETAPA 10.2 - VERIFICAÇÃO
# ============================================================
dados_disciplinas %>%
  distinct(
    Id_pessoa,
    nome_disciplina_1,
    tentativas,
    qtd_reprovacoes,
    aprovado_final
  ) %>%
  group_by(nome_disciplina_1) %>%
  summarise(
    alunos = n(),
    
    aprovados = sum(
      aprovado_final == 1, na.rm = TRUE
    ),
    
    nao_aprovados = sum(
      aprovado_final == 0, na.rm = TRUE
    ),
    
    sem_resultado = sum(
      is.na(aprovado_final)
    ),
    
    media_tentativas = mean(tentativas),
    
    media_reprovacoes = mean(qtd_reprovacoes),
    
    .groups = "drop"
  )


# ============================================================
# ETAPA 11 - UMA LINHA POR ALUNO E DISCIPLINA
# ============================================================
dados_disciplinas <- dados_disciplinas %>%
  mutate(
    # Priorizar registros com resultado acadêmico
    prioridade_mencao = as.integer(
      mencao_disciplina %in% c(
        "SS", "MS", "MM", "MI", "II", "SR", "CC"
      )
    )
  ) %>%
  group_by(Id_pessoa, nome_disciplina_1) %>%
  arrange(
    desc(prioridade_mencao),
    desc(periodo_cursou_disciplina),
    .by_group = TRUE
  ) %>%
  slice(1) %>%
  ungroup() %>%
  select(-prioridade_mencao)

# ============================================================
# ETAPA 11.2 - VALIDAÇÃO
# ============================================================
dados_disciplinas %>%
  summarise(
    total_registros = n(),
    total_alunos = n_distinct(Id_pessoa),
    total_disciplinas = n_distinct(nome_disciplina_1)
  )

# Verificar se ainda existe aluno com a mesma matéria repetida
dados_disciplinas %>%
  count(Id_pessoa, nome_disciplina_1) %>%
  filter(n > 1)

# ============================================================
# ETAPA 12 - BASE INDIVIDUAL
# ============================================================
# Criar uma base com uma linha por aluno
dados_tcc <- historico %>%
  group_by(Id_pessoa) %>%
  slice(1) %>%
  ungroup()

# Verificar a estrutura
dados_tcc %>%
  summarise(
    total_alunos = n(),
    ids_unicos = n_distinct(Id_pessoa)
  )

# Verificar quantos alunos não possuem
# nenhuma das seis disciplinas
dados_tcc %>%
  anti_join(
    dados_disciplinas %>%
      distinct(Id_pessoa),
    by = "Id_pessoa"
  ) %>%
  summarise(
    alunos_sem_disciplinas = n()
  )

# ============================================================
# ETAPA 13 - IDENTIFICAÇÃO DAS VARIÁVEIS INDIVIDUAIS
# ============================================================
# Conferir uma linha por aluno
dados_tcc %>%
  summarise(
    total_alunos = n(),
    ids_unicos = n_distinct(Id_pessoa)
  )

# Identificar as variáveis disponíveis
names(dados_tcc)

# ============================================================
# ETAPA 13.1 - INGRESSO DIRETO NO CURSO
# ============================================================
dados_tcc <- dados_tcc %>%
  mutate(
    ingresso_direto = case_when(
      is.na(periodo_ingressou_unb) |
        is.na(periodo_ingressou_curso) ~ NA_integer_,
      
      periodo_ingressou_unb ==
        periodo_ingressou_curso ~ 1L,
      
      TRUE ~ 0L
    )
  )

# Verificar a distribuição
dados_tcc %>%
  count(ingresso_direto)

# ============================================================
# ETAPA 13.2 - VERIFICAÇÃO
# ============================================================
dados_tcc %>%
  summarise(
    total_alunos = n(),
    
    ingresso_direto = sum(
      ingresso_direto == 1,
      na.rm = TRUE
    ),
    
    ingresso_nao_direto = sum(
      ingresso_direto == 0,
      na.rm = TRUE
    ),
    
    sem_informacao = sum(
      is.na(ingresso_direto)
    ),
    
    ingresso_curso_antes_unb = sum(
      periodo_ingressou_curso <
        periodo_ingressou_unb,
      na.rm = TRUE
    )
  )

# ============================================================
# ETAPA 14 - TEMPO ENTRE ENSINO MÉDIO E INGRESSO NO CURSO
# ============================================================
# Remover as variáveis criadas anteriormente
dados_tcc <- dados_tcc %>%
  select(
    -any_of(c(
      "ano_ingresso_curso",
      "ano_conclusao_medio",
      "tempo_apos_2grau",
      "ingresso_1ano"
    ))
  )

# Criar somente as duas variáveis de interesse
dados_tcc <- dados_tcc %>%
  mutate(
    tempo_apos_2grau =
      floor(as.numeric(periodo_ingressou_curso) / 10) -
      as.numeric(ano_conclusao_2_grau),
    
    ingresso_1ano = case_when(
      is.na(tempo_apos_2grau) ~ NA_integer_,
      tempo_apos_2grau < 0 ~ NA_integer_,
      tempo_apos_2grau == 1 ~ 1L,
      TRUE ~ 0L
    )
  )

dados_tcc %>%
  count(ingresso_1ano)

# ============================================================
# ETAPA 15 - IDADE NO INGRESSO NO CURSO
# ============================================================
dados_tcc <- dados_tcc %>%
  mutate(
    idade_ingresso = as.integer(
      floor(
        time_length(
          interval(
            as.Date(nascimento),
            as.Date(paste0(
              floor(as.numeric(periodo_ingressou_curso) / 10),
              "-",
              if_else(
                as.numeric(periodo_ingressou_curso) %% 10 == 1,
                "03-01",
                "08-01")))), "years"))))

dados_tcc %>%
  summarise(
    total_alunos = n(),
    idades_ausentes = sum(is.na(idade_ingresso)),
    idade_minima = min(idade_ingresso, na.rm = TRUE),
    idade_media = mean(idade_ingresso, na.rm = TRUE),
    idade_maxima = max(idade_ingresso, na.rm = TRUE),
    idades_menores_16 = sum(idade_ingresso < 16, na.rm = TRUE),
    idades_maiores_70 = sum(idade_ingresso > 70, na.rm = TRUE)
  )

# ============================================================
# ETAPA 16.1 - IDENTIFICAR MODALIDADES DE COTAS
# ============================================================
dados_tcc %>%
  count(sistema_cotas, cota, sort = TRUE) %>%
  print(n = Inf, width = Inf)

# ============================================================
# ETAPA 16 - VARIÁVEIS DE INGRESSO POR COTAS
# ============================================================
dados_tcc <- dados_tcc %>%
  mutate(
    ingresso_cotas = case_when(
      cota == "Universal" ~ 0L,
      
      sistema_cotas == "Sim" &
        str_detect(cota, regex(
          "Alta Renda|superior a 1,5",
          ignore_case = TRUE
        )) ~ 1L,
      
      sistema_cotas == "Sim" &
        str_detect(cota, regex(
          "igual ou inferior a 1,5|Baixa Renda",
          ignore_case = TRUE
        )) ~ 2L,
      
      TRUE ~ NA_integer_
    ),
    
    ingresso_cota_1 = case_when(
      !is.na(ingresso_cotas) ~ ingresso_cotas,
      
      sistema_cotas == "Sim" & !is.na(cota) ~ 3L,
      
      TRUE ~ NA_integer_
    )
  )

# Distribuição das duas variáveis
dados_tcc %>%
  count(ingresso_cotas, ingresso_cota_1, sort = TRUE)

# Conferir quais modalidades receberam cada classificação
dados_tcc %>%
  count(cota, ingresso_cotas, ingresso_cota_1) %>%
  print(n = Inf, width = Inf)

# ============================================================
# ETAPA 17.1 - CONSOLIDAR O PERÍODO DE SAÍDA
# ============================================================
dados_tcc <- dados_tcc %>%
  select(-any_of("periodo_final")) %>%
  left_join(
    historico_antes_duplicatas %>%
      group_by(Id_pessoa) %>%
      summarise(
        periodo_final = case_when(
          any(forma_saida_curso == "CONCLUÍDO") ~
            first(
              periodo_saida_curso[
                forma_saida_curso == "CONCLUÍDO"
              ]
            ),
          
          any(forma_saida_curso == "Ativo") ~
            as.character(
              max(periodo_cursou_disciplina, na.rm = TRUE)
            ),
          
          TRUE ~ first(
            periodo_saida_curso[
              !is.na(periodo_saida_curso)
            ],
            default = NA_character_
          )
        ),
        .groups = "drop"
      ),
    by = "Id_pessoa"
  )


# ============================================================
# ETAPA 17 - VARIÁVEL PANDEMIA
# ============================================================
# Definição operacional:
# 0 = Não esteve no curso durante a pandemia
# 1 = Ingressou antes e permaneceu durante a pandemia
# 2 = Ingressou durante a pandemia

# Período pandêmico considerado: 2020/1 a 2022/1
dados_tcc <- dados_tcc %>%
  mutate(
    pandemia = case_when(
      is.na(periodo_ingressou_curso) |
        is.na(periodo_final) ~ NA_integer_,
      
      as.numeric(periodo_ingressou_curso) >= 20201 &
        as.numeric(periodo_ingressou_curso) <= 20221 ~ 2L,
      
      as.numeric(periodo_ingressou_curso) < 20201 &
        as.numeric(periodo_final) >= 20201 ~ 1L,
      
      TRUE ~ 0L
    )
  )

# ============================================================
# ETAPA 17.2 - VERIFICAÇÃO
# ============================================================0
dados_tcc %>%
  count(pandemia, sort = TRUE)

dados_tcc %>%
  group_by(pandemia) %>%
  summarise(
    alunos = n(),
    ingresso_minimo = min(
      periodo_ingressou_curso, na.rm = TRUE
    ),
    ingresso_maximo = max(
      periodo_ingressou_curso, na.rm = TRUE
    ),
    .groups = "drop"
  )


# ============================================================
# ETAPA 18 - censura DE EVASÃO / CENSURA
# ============================================================
dados_tcc <- dados_tcc %>%
  mutate(
    censura = case_when(
      forma_saida_curso %in% c(
        "ABANDONO (NENHUMA MATRÍCULA)",
        "SOLICITAÇÃO ESPONTÂNEA",
        "TRANSF.P/OUTRA IES",
        "CANCELAMENTO JUDICIAL",
        "DECISÃO ADMINISTRATIVA",
        "EFETIVAÇÃO DE NOVO CADASTRO"
      ) ~ 1L,
      
      forma_saida_curso %in% c(
        "Ativo",
        "CONCLUÍDO",
        "INTEGRALIZAÇÃO DE DISCENTE"
      ) ~ 0L,
      
      TRUE ~ NA_integer_
    )
  )

# Verificar a distribuição
dados_tcc %>%
  count(censura)

# ============================================================
# ETAPA 19 - TEMPO DE SOBREVIVÊNCIA EM SEMESTRES
# ============================================================
dados_tcc <- dados_tcc %>%
  mutate(
    tempo_sobrevivencia =
      (
        floor(as.numeric(periodo_final) / 10) * 2 +
          as.numeric(periodo_final) %% 10
      ) -
      (
        floor(as.numeric(periodo_ingressou_curso) / 10) * 2 +
          as.numeric(periodo_ingressou_curso) %% 10
      ) + 1
  )

# ============================================================
# ETAPA 19.2 - VALIDAÇÃO DO TEMPO
# ============================================================
dados_tcc %>%
  summarise(
    total_alunos = n(),
    
    tempos_ausentes = sum(
      is.na(tempo_sobrevivencia)
    ),
    
    tempos_invalidos = sum(
      tempo_sobrevivencia <= 0,
      na.rm = TRUE
    ),
    
    periodos_especiais = sum(
      as.numeric(periodo_final) %% 10 == 0 |
        as.numeric(periodo_ingressou_curso) %% 10 == 0,
      na.rm = TRUE
    ),
    
    tempo_minimo = min(
      tempo_sobrevivencia, na.rm = TRUE
    ),
    
    tempo_medio = mean(
      tempo_sobrevivencia, na.rm = TRUE
    ),
    
    tempo_mediano = median(
      tempo_sobrevivencia, na.rm = TRUE
    ),
    
    tempo_maximo = max(
      tempo_sobrevivencia, na.rm = TRUE
    )
  )

dados_tcc %>%
  group_by(censura) %>%
  summarise(
    alunos = n(),
    tempo_minimo = min(tempo_sobrevivencia, na.rm = TRUE),
    tempo_mediano = median(tempo_sobrevivencia, na.rm = TRUE),
    tempo_maximo = max(tempo_sobrevivencia, na.rm = TRUE),
    .groups = "drop"
  )


# ============================================================
# ETAPA 20 - DISCIPLINAS EM COLUNAS
# ============================================================
dados_tcc <- dados_tcc %>%
  left_join(
    dados_disciplinas %>%
      select(
        Id_pessoa,
        nome_disciplina_1,
        mencao_disciplina,
        tentativas,
        qtd_reprovacoes,
        aprovado_final
      ) %>%
      pivot_wider(
        id_cols = Id_pessoa,
        names_from = nome_disciplina_1,
        values_from = c(
          mencao_disciplina,
          tentativas,
          qtd_reprovacoes,
          aprovado_final
        ),
        names_glue = "{.value}_{nome_disciplina_1}"
      ),
    by = "Id_pessoa"
  )

# Conferir se preservamos os 711 alunos
dados_tcc %>%
  summarise(
    total_alunos = n(),
    ids_unicos = n_distinct(Id_pessoa),
    eventos = sum(censura == 1, na.rm = TRUE),
    censurados = sum(censura == 0, na.rm = TRUE)
  )

# Verificar os nomes das novas colunas
names(dados_tcc)[grepl(
  "^(mencao_disciplina|tentativas|qtd_reprovacoes|aprovado_final)_",
  names(dados_tcc)
)]


# ============================================================
# ETAPA 21 - VALIDAÇÃO DA BASE FINAL
# ============================================================
dados_tcc %>%
  summarise(
    total_alunos = n(),
    
    ids_unicos = n_distinct(Id_pessoa),
    
    censura_ausente = sum(is.na(censura)),
    
    tempo_ausente = sum(is.na(tempo_sobrevivencia)),
    
    tempo_invalido = sum(
      tempo_sobrevivencia <= 0,
      na.rm = TRUE
    ),
    
    periodo_final_ausente = sum(
      is.na(periodo_final)
    ),
    
    taxa_reprovacao_ausente = sum(
      is.na(taxa_reprovacao)
    ),
    
    idade_ausente = sum(
      is.na(idade_ingresso)
    )
  )

# Conferir a classificação de evasão e censura
dados_tcc %>%
  count(
    forma_saida_curso,
    censura,
    sort = TRUE
  )

# ============================================================
# ETAPA 21.3 - LIMPEZA DAS COLUNAS DESNECESSÁRIAS
# ============================================================
dados_tcc <- dados_tcc %>%
  select(
    -any_of(c(
      "codigo_disciplina",
      "nome_disciplina",
      "nome_disciplina_1",
      "periodo_cursou_disciplina",
      "modalidade_disciplina",
      "mencao_disciplina",
      "creditos_disciplina",
      "aprovado",
      "media_semestre_aluno",
      "creditos_no_periodo",
      "creditos_aprovados_no_periodo",
      "sistema"
    ))
  )


# ============================================================
# ETAPA 22.1 - ESTRUTURA GERAL DA BASE
# ============================================================
dados_tcc %>%
  summarise(
    total_alunos = n(),
    ids_unicos = n_distinct(Id_pessoa),
    total_variaveis = ncol(dados_tcc),
    
    eventos = sum(censura == 1, na.rm = TRUE),
    censurados = sum(censura == 0, na.rm = TRUE),
    
    alunos_com_algum_na = sum(
      !complete.cases(dados_tcc)
    )
  )


# ============================================================
# ETAPA 22.2 - VALORES AUSENTES POR VARIÁVEL
# ============================================================
dados_tcc %>%
  summarise(
    across(
      everything(),
      list(
        n_na = ~ sum(is.na(.x)),
        percentual_na = ~ round(
          mean(is.na(.x)) * 100, 2
        )
      )
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = c("variavel", ".value"),
    names_pattern = "^(.*)_(n_na|percentual_na)$"
  ) %>%
  arrange(desc(percentual_na)) %>%
  print(n = Inf)

# ============================================================
# ETAPA 22.3 - NAs POR ALUNO
# ============================================================
dados_tcc %>%
  transmute(
    Id_pessoa,
    quantidade_na = rowSums(is.na(dados_tcc))
  ) %>%
  count(quantidade_na, sort = TRUE) %>%
  arrange(quantidade_na)


#==============================================================================================================================
#################################### ANÁLISE DE SOBREVIVÊNCIA #############################################
#==============================================================================================================================


#==========================================================
#EXPLORATÓRIA BANCO
#==========================================================

## vendo se precisa mudar alguma variável
dados_tcc %>%
  summarise(
    across(
      everything(),
      ~ class(.x)[1]
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variavel",
    values_to = "classe"
  ) %>%
  print(n = Inf)

## transformando ira em numerico
dados_tcc <- dados_tcc %>%
  mutate(
    ira = as.numeric(
      gsub(",", ".", as.character(ira))
    )
  )

##tirando o x de genero
dados_tcc <- dados_tcc %>%
  filter(genero != "X")

## arrumando a variavel raça
dados_tcc <- dados_tcc %>%
  mutate(
    raca = case_when(
      is.na(raca) |
        raca %in% c(
          "NULL",
          "Não Informado",
          "Não Cadastrada"
        ) ~ "Não Informado",
      
      TRUE ~ raca
    )
  )
dados_tcc %>%
  count(raca)

## Paleta de cores
cores_tcc <- c(
  amarelo      = "#F8C304",
  roxo         = "#6C1178",
  azul_claro   = "#0182B0",
  coral        = "#D95138",
  azul_escuro  = "#04558A",
  verde        = "#33965F",
  roxo_escuro  = "#340763",
  laranja      = "#E58B25",
  petroleo     = "#167D86",
  magenta      = "#B3428A"
)
## Tema personalizado do TCC
tema_tcc <- function() {
  theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(
        size = 18,
        face = "bold",
        color = "black",
        hjust = 0.5),
      plot.subtitle = element_text(
        size = 14,
        color = "black",
        hjust = 0.5),
      axis.title = element_text(
        size = 16,
        face = "bold",
        color = "black"),
      axis.text = element_text(
        size = 14,
        color = "black"),
      axis.text.x = element_text(
        size = 14,
        angle = 45,
        hjust = 1),
      axis.text.y = element_text(
        size = 14),
      legend.title = element_text(
        face = "bold",
        size = 14),
      legend.text = element_text(
        size = 13),
      
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      
      plot.background = element_rect(
        fill = "white",
        color = NA),
      panel.background = element_rect(
        fill = "white",
        color = NA),
      plot.margin = margin(15, 15, 15, 15))
}
# Função para salvar gráficos automaticamente
salvar_grafico <- function(grafico, nome) {
  ggsave(
    filename = file.path(
      pasta_graficos,
      paste0(nome, ".jpg")
    ),
    plot = grafico,
    width = 8,
    height = 5,
    device = "jpg"
  )
  
}

## Função para salvar os graficos sem ser ggplot
salvar_grafico_base <- function(nome, codigo) {
  jpeg(
    filename = file.path(
      pasta_graficos,
      paste0(nome, ".jpg")
    ),
    width = 2000,
    height = 1400,
    res = 300
  )
  
  on.exit(dev.off())
  
  eval(substitute(codigo), envir = parent.frame())
}

## Função para gráficos de colunas
grafico_colunas <- function(base, variavel,
                            titulo = NULL,
                            eixo_x = NULL,
                            eixo_y = "Frequência absoluta",
                            cor = cores_tcc["amarelo"]) {
  
  dados_grafico <- base %>%
    ungroup() %>%
    mutate(categoria = as.character(.data[[variavel]])) %>%
    # filter(!is.na(categoria)) %>%
    count(categoria, name = "frequencia") %>%
    mutate(
      percentual = frequencia / sum(frequencia)
    ) %>%
    arrange(desc(frequencia))
  
  if (is.null(eixo_x)) {
    eixo_x <- variavel
  }
  
  ggplot(
    dados_grafico,
    aes(
      x = reorder(categoria, -frequencia),
      y = frequencia
    )
  ) +
    geom_col(
      fill = cor,
      width = 0.7
    ) +
    geom_text(
      aes(
        label = scales::percent(
          percentual,
          accuracy = 0.1
        )
      ),
      vjust = -0.4,
      size = 4
    ) +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.12))
    ) +
    labs(
      title = titulo,
      x = eixo_x,
      y = eixo_y
    ) +
    tema_tcc()
}

## genero
genero_grafico <- grafico_colunas(dados_tcc_1, "genero", " ", "Genêro")
genero_grafico <- grafico_colunas(dados_tcc_0, "genero", " ", "Genêro, não cotistas")

## raca
raca_grafico <- grafico_colunas(dados_tcc_1, "raca", " ", "Raça cotistas")
raca_grafico <- grafico_colunas(dados_tcc_0, "raca", " ", "Raça não cotistas")

## tipo de escola segunda grau
segundo_grau_grafico <- grafico_colunas(dados_tcc_1, "segundo_grau_tipo_escola", " ", "Tipo de escola")
segundo_grau_grafico <- grafico_colunas(dados_tcc_0, "segundo_grau_tipo_escola", " ", "Tipo de escola não cotista")


## cursou matéria de verão
verao_grafico <- grafico_colunas(dados_tcc_1, "materia_verao", " ", "Cursou, cotista")
verao_grafico <- grafico_colunas(dados_tcc_0, "materia_verao", " ", "Cursou, não cotista")

## APC mencção
apc_mencao_grafico <- grafico_colunas(dados_tcc_1, "mencao_disciplina_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES", " ", "menção")
apc_mencao_grafico <- grafico_colunas(dados_tcc_0, "mencao_disciplina_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES", " ", "menção")

## bancos de dados mençaõ
banco_dados_mencao_grafico <- grafico_colunas(dados_tcc_1, "mencao_disciplina_BANCOS DE DADOS", " ", "menção")
banco_dados_mencao_grafico <- grafico_colunas(dados_tcc_0, "mencao_disciplina_BANCOS DE DADOS", " ", "menção")

## engenharia de software menção
ES_mencao_grafico <- grafico_colunas(dados_tcc_1, "mencao_disciplina_ENGENHARIA DE SOFTWARE", " ", "menção")
ES_mencao_grafico <- grafico_colunas(dados_tcc_0, "mencao_disciplina_ENGENHARIA DE SOFTWARE", " ", "menção")

## software básico menção
SB_mencao_grafico <- grafico_colunas(dados_tcc_1, "mencao_disciplina_SOFTWARE BASICO", " ", "menção")
SB_mencao_grafico <- grafico_colunas(dados_tcc_0, "mencao_disciplina_SOFTWARE BASICO", " ", "menção")

## calculo 1 menção
calculo1_mencao_grafico <- grafico_colunas(dados_tcc_1, "mencao_disciplina_CALCULO 1", " ", "menção")
calculo1_mencao_grafico <- grafico_colunas(dados_tcc_0, "mencao_disciplina_CALCULO 1", " ", "menção")

## Compiladores menção
Compiladores_mencao_grafico <- grafico_colunas(dados_tcc_1, "mencao_disciplina_COMPILADORES", " ", "menção")
Compiladores_mencao_grafico <- grafico_colunas(dados_tcc_0, "mencao_disciplina_COMPILADORES", " ", "menção")

## APC aprovado
apc_aprovado_grafico <- grafico_colunas(dados_tcc_1, "aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES", " ", "Aprovção")
apc_aprovado_grafico <- grafico_colunas(dados_tcc_0, "aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES", " ", "Aprovção")

## bancos de dados Aprovção
banco_dados_aprovacao_grafico <- grafico_colunas(dados_tcc_1, "aprovado_final_BANCOS DE DADOS", " ", "Aprovação")
banco_dados_aprovacao_grafico <- grafico_colunas(dados_tcc_0, "aprovado_final_BANCOS DE DADOS", " ", "Aprovação")

## engenharia de software Aprovção
ES_aprovacao_grafico <- grafico_colunas(dados_tcc_1, "aprovado_final_ENGENHARIA DE SOFTWARE", " ", "Aprovação")
ES_aprovacao_grafico <- grafico_colunas(dados_tcc_0, "aprovado_final_ENGENHARIA DE SOFTWARE", " ", "Aprovação")

## software básico Aprovção
SB_aprovacao_grafico <- grafico_colunas(dados_tcc_1, "aprovado_final_SOFTWARE BASICO", " ", "Aprovação")
SB_aprovacao_grafico <- grafico_colunas(dados_tcc_0, "aprovado_final_SOFTWARE BASICO", " ", "Aprovação")

## calculo 1 Aprovção
calculo1_aprovacao_grafico <- grafico_colunas(dados_tcc_1, "aprovado_final_CALCULO 1", " ", "Aprovação")
calculo1_aprovacao_grafico <- grafico_colunas(dados_tcc_0, "aprovado_final_CALCULO 1", " ", "Aprovação")

## Compiladores Aprovção
Compiladores_aprovacao_grafico <- grafico_colunas(dados_tcc_1, "aprovado_final_COMPILADORES", " ", "Aprovação")
Compiladores_aprovacao_grafico <- grafico_colunas(dados_tcc_0, "aprovado_final_COMPILADORES", " ", "Aprovação")

## APC quantidade de vezes cursadas
apc_qtd_cursada_grafico <- grafico_colunas(dados_tcc_1, "tentativas_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES", " ", "Quantidade")
apc_qtd_cursada_grafico <- grafico_colunas(dados_tcc_0, "tentativas_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES", " ", "Quantidade")

## bancos de dados quantidade de vezes cursadas
banco_dados_qtd_cursada_grafico <- grafico_colunas(dados_tcc_1, "tentativas_BANCOS DE DADOS", " ", "Quantidade")
banco_dados_qtd_cursada_grafico <- grafico_colunas(dados_tcc_0, "tentativas_BANCOS DE DADOS", " ", "Quantidade")

## engenharia de software quantidade de vezes cursadas
ES_qtd_cursada_grafico <- grafico_colunas(dados_tcc_1, "tentativas_ENGENHARIA DE SOFTWARE", " ", "Quantidade")
ES_qtd_cursada_grafico <- grafico_colunas(dados_tcc_0, "tentativas_ENGENHARIA DE SOFTWARE", " ", "Quantidade")

## software básico quantidade de vezes cursadas
SB_qtd_cursada_grafico <- grafico_colunas(dados_tcc_1, "tentativas_SOFTWARE BASICO", " ", "Quantidade")
SB_qtd_cursada_grafico <- grafico_colunas(dados_tcc_0, "tentativas_SOFTWARE BASICO", " ", "Quantidade")

## calculo 1 quantidade de vezes cursadas
calculo1_qtd_cursada_grafico <- grafico_colunas(dados_tcc_1, "tentativas_CALCULO 1", " ", "Quantidade")
calculo1_qtd_cursada_grafico <- grafico_colunas(dados_tcc_0, "tentativas_CALCULO 1", " ", "Quantidade")

## Compiladores quantidade de vezes cursadas
Compiladores_qtd_cursada_grafico <- grafico_colunas(dados_tcc_1, "tentativas_COMPILADORES", " ", "Quantidade")
Compiladores_qtd_cursada_grafico <- grafico_colunas(dados_tcc_0, "tentativas_COMPILADORES", " ", "Quantidade")

## APC quantidade de reprovação
apc_qtd_reprov_grafico <- grafico_colunas(dados_tcc_1, "qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES", " ", "Quantidade")
apc_qtd_reprov_grafico <- grafico_colunas(dados_tcc_0, "qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES", " ", "Quantidade")

## bancos de dados quantidade de reprovação
banco_dados_qtd_reprov_grafico <- grafico_colunas(dados_tcc_1, "qtd_reprovacoes_BANCOS DE DADOS", " ", "Quantidade")
banco_dados_qtd_reprov_grafico <- grafico_colunas(dados_tcc_0, "qtd_reprovacoes_BANCOS DE DADOS", " ", "Quantidade")

## engenharia de software quantidade de reprovação
ES_qtd_reprov_grafico <- grafico_colunas(dados_tcc_1, "qtd_reprovacoes_ENGENHARIA DE SOFTWARE", " ", "Quantidade")
ES_qtd_reprov_grafico <- grafico_colunas(dados_tcc_0, "qtd_reprovacoes_ENGENHARIA DE SOFTWARE", " ", "Quantidade")

## software básico quantidade de reprovação
SB_qtd_reprov_grafico <- grafico_colunas(dados_tcc_1, "qtd_reprovacoes_SOFTWARE BASICO", " ", "Quantidade")
SB_qtd_reprov_grafico <- grafico_colunas(dados_tcc_0, "qtd_reprovacoes_SOFTWARE BASICO", " ", "Quantidade")

## calculo 1 quantidade de reprovação
calculo1_qtd_reprov_grafico <- grafico_colunas(dados_tcc_1, "qtd_reprovacoes_CALCULO 1", " ", "Quantidade")
calculo1_qtd_reprov_grafico <- grafico_colunas(dados_tcc_0, "qtd_reprovacoes_CALCULO 1", " ", "Quantidade")

## Compiladores quantidade de reprovação
Compiladores_qtd_reprov_grafico <- grafico_colunas(dados_tcc_1, "qtd_reprovacoes_COMPILADORES", " ", "Quantidade")
Compiladores_qtd_reprov_grafico <- grafico_colunas(dados_tcc_0, "qtd_reprovacoes_COMPILADORES", " ", "Quantidade")

## ingresso após o ensino médio
ensino_medio_grafico <- grafico_colunas(dados_tcc_1, "ingresso_1ano", " ", "Ingresso, cotista")
ensino_medio_grafico <- grafico_colunas(dados_tcc_0, "ingresso_1ano", " ", "Ingresso, não cotista")

## tempo de ingresso após o ensino médio
ingresso_1anoem <- grafico_colunas(dados_tcc_1, "ingresso_1ano", " ", "Ingresso")
ingresso_1anoem <- grafico_colunas(dados_tcc_0, "ingresso_1ano", " ", "Ingresso")

## ingresso direto no curso
ingresso_direto_grafico <- grafico_colunas(dados_tcc_1, "ingresso_direto", " ", "Ingresso")
ingresso_direto_grafico <- grafico_colunas(dados_tcc_0, "ingresso_direto", " ", "Ingresso")

## pandemia
pandemia_grafico <- grafico_colunas(dados_tcc_1, "pandemia", " ", "Pandemia")
pandemia_grafico <- grafico_colunas(dados_tcc_0, "pandemia", " ", "Pandemia")

##censura
censura_grafico <- grafico_colunas(dados_tcc_1, "censura", " ", "Censura")
censura_grafico <- grafico_colunas(dados_tcc_0, "censura", " ", "Censura")

# ============================================================
# GRÁFICO BIVARIADO DE BARRAS
# ============================================================
grafico_barras <- function(base, variavel,
                           titulo = NULL,
                           eixo_x = NULL) {
  
  dados_grafico <- base %>%
    ungroup() %>%
    filter(
      !is.na(.data[[variavel]]),
      !is.na(censura)
    ) %>%
    mutate(
      categoria = as.factor(.data[[variavel]]),
      censura = factor(censura, levels = c(0, 1))
    ) %>%
    count(categoria, censura) %>%
    group_by(categoria) %>%
    mutate(
      percentual = n / sum(n)
    ) %>%
    ungroup()
  
  ggplot(
    dados_grafico,
    aes(
      x = categoria,
      y = n,
      fill = censura
    )
  ) +
    geom_col(
      position = position_dodge(width = 0.8),
      width = 0.7
    ) +
    geom_text(
      aes(
        label = scales::percent(
          percentual,
          accuracy = 0.1
        )
      ),
      position = position_dodge(width = 0.8),
      vjust = -0.4,
      size = 3.8
    ) +
    scale_fill_manual(
      values = unname(cores_tcc)[1:2]
    ) +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.12))
    ) +
    labs(
      title = titulo,
      x = eixo_x,
      y = "Frequência absoluta",
      fill = "censura"
    ) +
    tema_tcc()
}

##genero
grafico_generobi <- grafico_barras(
  dados_tcc_1,
  "genero",
  titulo = " ",
  eixo_x = "Gênero"
); grafico_generobi

grafico_generobi <- grafico_barras(
  dados_tcc_0,
  "genero",
  titulo = " ",
  eixo_x = "Gênero, não cotistas"
); grafico_generobi


##raca
grafico_racabi <- grafico_barras(
  dados_tcc_1,
  "raca",
  titulo = " ",
  eixo_x = "Raça, cotistas"
); grafico_racabi

grafico_racabi <- grafico_barras(
  dados_tcc_0,
  "raca",
  titulo = " ",
  eixo_x = "Raça, não cotistas"
); grafico_racabi

##tipo de escola
grafico_segundograubi <- grafico_barras(
  dados_tcc_1,
  "segundo_grau_tipo_escola",
  titulo = " ",
  eixo_x = "Tipo de escola"
); grafico_segundograubi

grafico_segundograubi <- grafico_barras(
  dados_tcc_0,
  "segundo_grau_tipo_escola",
  titulo = " ",
  eixo_x = "Tipo de escola não cotista"
); grafico_segundograubi

##materia de verao
grafico_veraobi <- grafico_barras(
  dados_tcc_1,
  "materia_verao",
  titulo = " ",
  eixo_x = "Cursou materia de verao, cotista"
); grafico_veraobi

grafico_veraobi <- grafico_barras(
  dados_tcc_0,
  "materia_verao",
  titulo = " ",
  eixo_x = "Cursou materia de verao, cotista"
); grafico_veraobi

##ingresso apos ano 
grafico_ingresso_apos1bi <- grafico_barras(
  dados_tcc_1,
  "ingresso_1ano",
  titulo = " ",
  eixo_x = "ingresso, cotista"
); grafico_ingresso_apos1bi

grafico_ingresso_apos1bi <- grafico_barras(
  dados_tcc_1,
  "ingresso_1ano",
  titulo = " ",
  eixo_x = "ingresso, não cotista"
); grafico_ingresso_apos1bi



##pandemia
grafico_pandemiabi <- grafico_barras(
  dados_tcc_1,
  "pandemia",
  titulo = " ",
  eixo_x = "Cursou na pandemia"
); grafico_pandemiabi

grafico_pandemiabi <- grafico_barras(
  dados_tcc_0,
  "pandemia",
  titulo = " ",
  eixo_x = "Cursou na pandemia"
); grafico_pandemiabi


#==========================================================
#   VARIÁVEIS CONTINUAS
#==========================================================
# ============================================================
# HISTOGRAMA DAS VARIÁVEIS CONTÍNUAS
# ============================================================
grafico_histograma <- function(base, variavel,
                               titulo = NULL,
                               eixo_x = NULL,
                               binwidth = 5,
                               cor = cores_tcc[1]) {
  
  dados_grafico <- base %>%
    ungroup() %>%
    filter(!is.na(.data[[variavel]]))
  
  if (!is.numeric(dados_grafico[[variavel]])) {
    stop(paste("A variável", variavel, "não é numérica."))
  }
  
  ggplot(
    dados_grafico,
    aes(x = .data[[variavel]])
  ) +
    geom_histogram(
      binwidth = binwidth,
      boundary = 0,
      fill = cor,
      color = "white",
      alpha = 0.85
    ) +
    scale_x_continuous(
      breaks = scales::breaks_width(binwidth)
    ) +
    labs(
      title = titulo,
      x = eixo_x,
      y = "Frequência"
    ) +
    tema_tcc()
}

##
hist_idade <- grafico_histograma(
  dados_tcc,
  "idade_ingresso",
  titulo = " ",
  eixo_x = "Idade (anos)",
  binwidth = 5
)
salvar_grafico(hist_idade, "idade_hist")


hist_ira <- grafico_histograma(
  dados_tcc,
  "ira",
  titulo = " ",
  eixo_x = "IRA",
  binwidth = 0.5
)
salvar_grafico(hist_ira, "ira_hist")

hist_reprovacao <- grafico_histograma(
  dados_tcc,
  "taxa_reprovacao",
  titulo = " ",
  eixo_x = "Taxa de reprovação",
  binwidth = 0.1
)
salvar_grafico(hist_reprovacao, "reprovacao_hist")

##  
hist_creditos <- grafico_histograma(
  dados_tcc,
  "total_creditos_cursados_aluno",
  titulo = " ",
  eixo_x = "Creditos cursados",
  binwidth = 50
)
salvar_grafico(hist_creditos, "creditos_hist")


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

## tempo por censura
tempo <- grafico_boxplot(
  dados_tcc,
  "tempo_sobrevivencia",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "Tempo em semestres"
)
salvar_grafico(tempo, "tempo_boxplot")


## idade por censura
idade <- grafico_boxplot(
  dados_tcc,
  "idade_ingresso",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "Idade (anos)"
)
salvar_grafico(idade, "idade_boxplot")

## ira por censura
ira <- grafico_boxplot(
  dados_tcc,
  "ira",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "ira"
)
salvar_grafico(ira, "ira_boxplot")

## taxa de reprovação por censura
tx_reprovacao <- grafico_boxplot(
  dados_tcc,
  "total_reprovacoes",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "taxa de reprovação"
)
salvar_grafico(tx_reprovacao, "tx_reprovacao_boxplot")

## total de creditos cursados
creditos_cursados <- grafico_boxplot(
  dados_tcc,
  "total_creditos_cursados_aluno",
  grupo = "censura",
  titulo = " ",
  eixo_x = "censura",
  eixo_y = "creditos cursados"
)
salvar_grafico(creditos_cursados, "creditos_boxplot")

#==========================================================
#EXPLORATÓRIA SOBREVIVÊNCIA
#==========================================================
########## Analise descritiva ############
km_geral <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~1,conf.int = T); summary(km_geral)
plot(km_geral, conf.int = F, mark.time = T, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)

H_km <- -log(km_geral$surv)
plot(H_km, type = "s")
salvar_grafico_base("kaplan_meier_geral", {plot(km_geral)})

TTT(dados_tcc$tempo_sobrevivencia, col = "#6c1178", lwd = 2.5, grid = TRUE, lty = 2)

#__________________________________________________________
## Para cada variável 
#_____________________________________________________________

## Genero
km_genero <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$genero, conf.int = T); summary(km_genero)
plot(km_genero, conf.int = F, col = cores_tcc, lty = 1, xaxt = "n", xlim = c(0, 22))
axis(1, at = seq(0, 22, by = 2), labels = seq(0, 22, by = 2), cex.axis = 0.8)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$genero)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_genero <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$genero, rho = 1); teste_genero

## Cotas
#km_cota <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$sistema_cotas, conf.int = T); summary(km_cota)
#plot(km_cota, conf.int = F, col = cores_tcc, lty = 1)
#legend("bottomleft",
#       legend = levels(as.factor(dados_tcc$sistema_cotas)),
#       col = cores_tcc,
#       lty = 1,
#       bty = "n",
#       cex = 0.8)
#teste_cota <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$sistema_cotas, rho = 1); teste_cota


## raca
km_raca <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$raca, conf.int = T); summary(km_raca)
plot(km_raca, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$raca)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_raca <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$raca, rho = 1); teste_raca


## segundo grau tipo de escola
km_grau <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$segundo_grau_tipo_escola, conf.int = T); summary(km_grau)
plot(km_grau, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$segundo_grau_tipo_escola)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_grau <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$segundo_grau_tipo_escola, rho = 1); teste_grau


## Forma de ingresso no curso
km_ingresso <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$forma_ingresso_unb, conf.int = T); summary(km_ingresso)
plot(km_ingresso, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$forma_ingresso_unb)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_ingresso <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$forma_ingresso_unb, rho = 1); teste_ingresso

## materia de verao
km_verao <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$materia_verao, conf.int = T); summary(km_verao)
plot(km_verao, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$materia_verao)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_verao <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$materia_verao, rho = 0); teste_verao


## APC menção
km_apc_men <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`mencao_disciplina_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, conf.int = T); summary(km_apc_men)
plot(km_apc_men, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`mencao_disciplina_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_apc_men <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`mencao_disciplina_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, rho = 1); teste_apc_men

## APC aprovado
km_apc_aprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, conf.int = T); summary(km_apc_aprov)
plot(km_apc_aprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_apc_aprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`aprovado_final_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, rho = 0); teste_apc_aprov

## APC tentativas
km_apc_qtd <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`tentativas_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, conf.int = T); summary(km_apc_qtd)
plot(km_apc_qtd, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`tentativas_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_apc_qtd <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`tentativas_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, rho = 1); teste_apc_qtd

## APC reprovação
km_apc_reprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, conf.int = T); summary(km_apc_reprov)
plot(km_apc_reprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_apc_reprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`qtd_reprovacoes_ALGORITMOS E PROGRAMAÇÃO DE COMPUTADORES`, rho = 1); teste_apc_reprov



## Banco de dados menção
km_bd_men <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`mencao_disciplina_BANCOS DE DADOS`, conf.int = T); summary(km_bd_men)
plot(km_bd_men, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`mencao_disciplina_BANCOS DE DADOS`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_bd_men <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`mencao_disciplina_BANCOS DE DADOS`, rho = 1); teste_bd_men

## BANCOS DE DADOS aprovado
km_bd_aprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`aprovado_final_BANCOS DE DADOS`, conf.int = T); summary(km_bd_aprov)
plot(km_bd_aprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`aprovado_final_BANCOS DE DADOS`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_bd_aprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`aprovado_final_BANCOS DE DADOS`, rho = 1); teste_apc_aprov

## BANCOS DE DADOS qtd de vezes cursou
km_bd_qtd <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`tentativas_BANCOS DE DADOS`, conf.int = T); summary(km_bd_qtd)
plot(km_bd_qtd, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`tentativas_BANCOS DE DADOS`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_bd_qtd <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`tentativas_BANCOS DE DADOS`, rho = 1); teste_bd_qtd

## Banco de dados reprovação
km_bd_reprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`qtd_reprovacoes_BANCOS DE DADOS`, conf.int = T); summary(km_bd_reprov)
plot(km_bd_reprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`qtd_reprovacoes_BANCOS DE DADOS`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_bd_reprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`qtd_reprovacoes_BANCOS DE DADOS`, rho = 1); teste_bd_reprov


## ENGENHARIA DE SOFTWARE menção
km_es_men <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`mencao_disciplina_ENGENHARIA DE SOFTWARE`, conf.int = T); summary(km_es_men)
plot(km_es_men, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`mencao_disciplina_ENGENHARIA DE SOFTWARE`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_es_men <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`mencao_disciplina_ENGENHARIA DE SOFTWARE`, rho = 1); teste_es_men

## ENGENHARIA DE SOFTWARE aprovado
km_es_aprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`aprovado_final_ENGENHARIA DE SOFTWARE`, conf.int = T); summary(km_es_aprov)
plot(km_es_aprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`aprovado_final_ENGENHARIA DE SOFTWARE`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_es_aprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`aprovado_final_ENGENHARIA DE SOFTWARE`, rho = 1); teste_es_aprov

## ENGENHARIA DE SOFTWARE qtd de vezes cursou
km_es_qtd <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`tentativas_ENGENHARIA DE SOFTWARE`, conf.int = T); summary(km_es_qtd)
plot(km_es_qtd, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`tentativas_ENGENHARIA DE SOFTWARE`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_es_qtd <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`tentativas_ENGENHARIA DE SOFTWARE`, rho = 1); teste_es_qtd

## ENGENHARIA DE SOFTWARE reprovação
km_es_reprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`qtd_reprovacoes_ENGENHARIA DE SOFTWARE`, conf.int = T); summary(km_es_reprov)
plot(km_es_reprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`qtd_reprovacoes_ENGENHARIA DE SOFTWARE`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_es_reprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`qtd_reprovacoes_ENGENHARIA DE SOFTWARE`, rho = 1); teste_es_reprov


## SOFTWARE BASICO menção
km_sb_men <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`mencao_disciplina_SOFTWARE BASICO`, conf.int = T); summary(km_sb_men)
plot(km_sb_men, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`mencao_disciplina_SOFTWARE BASICO`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_sb_men <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`mencao_disciplina_SOFTWARE BASICO`, rho = 1); teste_sb_men

## SOFTWARE BASICO aprovado
km_sb_aprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`aprovado_final_SOFTWARE BASICO`, conf.int = T); summary(km_sb_aprov)
plot(km_sb_aprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`aprovado_final_SOFTWARE BASICO`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_sb_aprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`aprovado_final_SOFTWARE BASICO`, rho = 1); teste_sb_aprov

## SOFTWARE BASICO qtd de vezes cursou
km_sb_qtd <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`tentativas_SOFTWARE BASICO`, conf.int = T); summary(km_sb_qtd)
plot(km_sb_qtd, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`tentativas_SOFTWARE BASICO`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_sb_qtd <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`tentativas_SOFTWARE BASICO`, rho = 1); teste_sb_qtd

## SOFTWARE BASICO reprovação
km_sb_reprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`qtd_reprovacoes_SOFTWARE BASICO`, conf.int = T); summary(km_sb_reprov)
plot(km_sb_reprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`qtd_reprovacoes_SOFTWARE BASICO`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_sb_reprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`qtd_reprovacoes_SOFTWARE BASICO`, rho = 1); teste_sb_reprov


## CÁLCULO 1 menção
km_c1_men <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`mencao_disciplina_CALCULO 1`, conf.int = T); summary(km_c1_men)
plot(km_c1_men, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`mencao_disciplina_CALCULO 1`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_cal_men <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`mencao_disciplina_CALCULO 1`, rho = 1); teste_cal_men

## CÁLCULO 1 aprovado
km_c1_aprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`aprovado_final_CALCULO 1`, conf.int = T); summary(km_c1_aprov)
plot(km_c1_aprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`aprovado_final_CALCULO 1`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_c1_aprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`aprovado_final_CALCULO 1`, rho = 0); teste_c1_aprov

## CÁLCULO 1 qtd de vezes cursou
km_c1_qtd <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`tentativas_CALCULO 1`, conf.int = T); summary(km_c1_qtd)
plot(km_c1_qtd, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`tentativas_CALCULO 1`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_c1_qtd <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`tentativas_CALCULO 1`, rho = 1); teste_c1_qtd

## CALCULO1 reprovação
km_c1_reprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`qtd_reprovacoes_CALCULO 1`, conf.int = T); summary(km_c1_reprov)
plot(km_c1_reprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`qtd_reprovacoes_CALCULO 1`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_c1_reprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`qtd_reprovacoes_CALCULO 1`, rho = 1); teste_c1_reprov


## COMPILADORES menção
km_com_men <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$mencao_disciplina_COMPILADORES, conf.int = T); summary(km_com_men)
plot(km_com_men, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$mencao_disciplina_COMPILADORES)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_com_men <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$mencao_disciplina_COMPILADORES, rho = 1); teste_com_men

## COMPILADORES aprovado (todos são aprovados)
km_com_aprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$aprovado_final_COMPILADORES, conf.int = T); summary(km_com_aprov)
plot(km_com_aprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$aprovado_final_COMPILADORES)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_com_aprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$aprovado_final_COMPILADORES, rho = 0); teste_com_aprov

## COMPILADORES qtd de vezes cursou
km_com_qtd <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$tentativas_COMPILADORES, conf.int = T); summary(km_com_qtd)
plot(km_com_qtd, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$tentativas_COMPILADORES)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_com_qtd <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$tentativas_COMPILADORES, rho = 1); teste_com_qtd

## COMPILADPRES reprovação
km_com_reprov <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$`qtd_reprovacoes_COMPILADORES`, conf.int = T); summary(km_com_reprov)
plot(km_com_reprov, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$`qtd_reprovacoes_COMPILADORES`)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_com_reprov <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$`qtd_reprovacoes_COMPILADORES`, rho = 1); teste_com_reprov


## Ingresso após o ensino medio 
km_pos_medio <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$ingresso_1ano, conf.int = T); summary(km_pos_medio)
plot(km_pos_medio, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$ingresso_1ano)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_1ano <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$ingresso_1ano, rho = 0); teste_1ano

## Ingresso direto no curso (todos entraram direto no curso)
km_direto_curso <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$ingresso_direto, conf.int = T); summary(km_direto_curso)
plot(km_direto_curso, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$ingresso_direto)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)

## pandemia
km_pandemia <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$pandemia, conf.int = T); summary(km_pandemia)
plot(km_pandemia, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$pandemia)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_pandemia <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$pandemia, rho = 1); teste_pandemia

## cotas_renda
km_cota_renda <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$ingresso_cotas, conf.int = T); summary(km_cota_renda)
plot(km_cota_renda, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$ingresso_cotas)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_cota1 <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$ingresso_cotas, rho = 1); teste_cota1


## cotas_renda
km_cota_renda1 <- survfit(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~dados_tcc$ingresso_cota_1, conf.int = T); summary(km_cota_renda)
plot(km_cota_renda, conf.int = F, col = cores_tcc, lty = 1)
legend("bottomleft",
       legend = levels(as.factor(dados_tcc$ingresso_cota_1)),
       col = cores_tcc,
       lty = 1,
       bty = "n",
       cex = 0.8)
teste_cota2 <-  survdiff(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ dados_tcc$ingresso_cota_1, rho = 1); teste_cota2


#==========================================================
#COMPARAÇÃO ENTRE AS CURAVAS
#==========================================================
####################################### Modelo de regressão weibull #######################################
W_km <- survreg(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~1, dist = "weibull"); summary(W_km)
####################################### Modelo de regressão extremo #######################################
log_logis <- survreg(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~1, dist = "loglogistic"); summary(log_logis)
####################################### Modelo de lognormal #######################################
modelo_lognormal <- survreg(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura)~1, dist = "lognormal"); summary(modelo_lognormal)
####################################### Modelo de Gamaa #######################################
modelo_gamma <- flexsurvreg(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ 1, dist = "gamma"); summary(modelo_gamma)
####################################### Modelo de Gamaa generalizada #######################################
modelo_gengamma <- flexsurvreg(Surv(dados_tcc$tempo_sobrevivencia, dados_tcc$censura) ~ 1, dist = "gengamma"); summary(modelo_gengamma)


### sobrevivencia da weibull
# Weibull: forma = 1/scala, scala = exp(Intercept)
as.numeric(dados_tcc$tempo_sobrevivencia)
t_seq <- seq(0, max(dados_tcc$tempo_sobrevivencia, na.rm = TRUE)) # primeiro ordenar os tempos
s_weibull <- pweibuladesaos_weibull <- pweibull(t_seq,
                                                shape = 1 / W_km$scale,
                                                scale = exp(coef(W_km)),
                                                lower.tail = FALSE)


### sobrevivencia da valor extremo
s_loglogis <- pweibuladesaos_weibull <- pweibull(t_seq,
                                                 shape = 1 / log_logis$scale,
                                                 scale = exp(coef(log_logis)),
                                                 lower.tail = FALSE)
### Sobrevivencia lognormal
s_lognormal <- pweibuladesaos_lognormal <- pweibull(t_seq,
                                                    shape = 1 / modelo_lognormal$scale,
                                                    scale = exp(coef(modelo_lognormal)),
                                                    lower.tail = FALSE)
### Sobrevivencia gamma
s_gamma <- summary(modelo_gamma, t = t_seq, type = "survival", se = FALSE)[[1]]$est

### Sobrevivencia gamma generalizada
s_gengamma <- summary(modelo_gengamma, t = t_seq, type = "survival", se = FALSE)[[1]]$est

plot(km_geral,
     col  = "black", lwd = 2,
     xlab = "Tempo (semestres)", ylab = "S(t)",
     main = " ",
     conf.int = FALSE)
lines(t_seq, s_weibull,  col = "#F8C304",   lwd = 2, lty = 2)
lines(t_seq, s_loglogis,  col = "#6C1178",   lwd = 2, lty = 2)
lines(t_seq, s_lognormal,  col = "#0182B0",   lwd = 2, lty = 2)
lines(t_seq, s_gamma,  col = "#D95138",   lwd = 2, lty = 2)
lines(t_seq, s_gengamma,  col = "#33965F",   lwd = 2, lty = 2)
legend("bottomleft", 
       legend = c( "Kaplan-Meier","Weibull", "Log-logística", "Log-normal", "Gama", "Gama Generalizada"),
       col = c( "black","#F8C304", "#6C1178", "#0182B0", "#D95138", "#33965F"),
       lty = c(1, 1, 1, 1, 1, 1), lwd = 2, bty = "n")


############## ajuste pelo flexsurv
library(flexsurv)
W_flex   <- flexsurvreg(Surv(tempo_sobrevivencia, censura) ~ 1, data = dados_tcc, dist = "weibull")
LL_flex  <- flexsurvreg(Surv(tempo_sobrevivencia, censura) ~ 1, data = dados_tcc, dist = "llogis")
LN_flex  <- flexsurvreg(Surv(tempo_sobrevivencia, censura) ~ 1, data = dados_tcc, dist = "lnorm")

modelos <- list(
  "Weibull"           = W_flex,
  "Log-logística"     = LL_flex,
  "Log-normal"        = LN_flex,
  "Gama"              = modelo_gamma,
  "Gama Generalizada" = modelo_gengamma
)

n <- nrow(dados_tcc)

tabela_ajuste <- data.frame(
  Modelo     = names(modelos),
  Parametros = sapply(modelos, function(m) m$npars),
  logLik     = sapply(modelos, function(m) as.numeric(logLik(m))),
  AIC        = sapply(modelos, AIC)
)
tabela_ajuste$BIC <- -2 * tabela_ajuste$logLik + tabela_ajuste$Parametros * log(n)

tabela_ajuste <- tabela_ajuste[order(tabela_ajuste$AIC), ]
rownames(tabela_ajuste) <- NULL
tabela_ajuste[, -1] <- round(tabela_ajuste[, -1], 2)
tabela_ajuste

estat_trv <- 2 * (as.numeric(logLik(modelo_gengamma)) - as.numeric(logLik(W_flex)))
gl        <- modelo_gengamma$npars - W_flex$npars   # = 1
p_valor   <- pchisq(estat_trv, df = gl, lower.tail = FALSE)

data.frame(Estatistica = round(estat_trv, 3), GL = gl, p_valor = round(p_valor, 4))



#=================================================================
## Análise comparativa das cotas
#=================================================================
## var categóricas
# Tipo de escola
dados_tcc %>%
  filter(!is.na(sistema_cotas), !is.na(segundo_grau_tipo_escola)) %>%
  count(sistema_cotas, segundo_grau_tipo_escola) %>%
  group_by(sistema_cotas) %>%
  mutate(percentual = round(100 * n / sum(n), 1))

# Pandemia
dados_tcc %>%
  filter(!is.na(sistema_cotas), !is.na(pandemia)) %>%
  count(sistema_cotas, pandemia) %>%
  group_by(sistema_cotas) %>%
  mutate(percentual = round(100 * n / sum(n), 1))

# Gênero
dados_tcc %>%
  filter(!is.na(sistema_cotas), !is.na(genero)) %>%
  count(sistema_cotas, genero) %>%
  group_by(sistema_cotas) %>%
  mutate(percentual = round(100 * n / sum(n), 1))

### teste de associação
# Tipo de escola
tab_escola <- table(dados_tcc$sistema_cotas, dados_tcc$segundo_grau_tipo_escola)

teste_escola <- chisq.test(tab_escola)
teste_escola
teste_escola$expected

# Pandemia
tab_pandemia <- table(dados_tcc$sistema_cotas, dados_tcc$pandemia)

teste_pandemia <- chisq.test(tab_pandemia)
teste_pandemia
teste_pandemia$expected

# Gênero
tab_genero <- table(dados_tcc$sistema_cotas, dados_tcc$genero)

teste_genero <- chisq.test(tab_genero)
teste_genero
teste_genero$expected

fisher.test(tab_genero)


## var  continuas
#cotas x ira
cotas_ira <- grafico_boxplot(
  dados_tcc,
  "ira",
  grupo = "sistema_cotas",
  titulo = " ",
  eixo_x = "Cotas",
  eixo_y = "Ira"
)
salvar_grafico(cotas_ira, "cotas_ira_boxplot")

#cotas x taxa de reprovação
cotas_reprovacao <- grafico_boxplot(
  dados_tcc,
  "taxa_reprovacao",
  grupo = "sistema_cotas",
  titulo = " ",
  eixo_x = "Cotas",
  eixo_y = "Taxa de reprovação"
)
salvar_grafico(cotas_reprovacao, "cotas_reprovacao_boxplot")

## teste de hipóteses
# IRA
wilcox.test(
  ira ~ sistema_cotas,
  data = dados_tcc,
  exact = FALSE
)

# Taxa de reprovação
wilcox.test(
  taxa_reprovacao ~ sistema_cotas,
  data = dados_tcc,
  exact = FALSE
)



# Estatísticas descritivas por grupo
dados_tcc %>%
  group_by(sistema_cotas) %>%
  summarise(
    mediana_ira = median(ira, na.rm = TRUE),
    media_ira = mean(ira, na.rm = TRUE),
    dp_ira = sd(ira, na.rm = TRUE),
    
    mediana_reprovacao = median(taxa_reprovacao, na.rm = TRUE),
    media_reprovacao = mean(taxa_reprovacao, na.rm = TRUE),
    dp_reprovacao = sd(taxa_reprovacao, na.rm = TRUE)
  )





