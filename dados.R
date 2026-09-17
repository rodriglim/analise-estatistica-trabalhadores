
#Bibliotecas do R
library(readxl)
library(DT)
library(htmltools)

dados <- read_excel("trabalhadores.xlsx")


frequenciaSexo <- table(dados$Sexo)
qtdPessoas <- sum(frequenciaSexo)

CalculoPorcentagem <- prop.table(frequenciaSexo/qtdPessoas)*100

tabelaSexo <- data.frame(
    Sexo = names(frequenciaSexo), 
    Quantidade = as.vector(frequenciaSexo),
    Porcentagem = paste0(round(as.vector(CalculoPorcentagem), 2), "%"))

tabelaSexo <- rbind(
    tabelaSexo,
    data.frame(
    Sexo = "Total",
    Quantidade = sum(frequenciaSexo), 
    Porcentagem = "100%"
  )
)

View(tabelaSexo)

frequenciaEscolaridade <- table(dados$Escolaridade)
qtdPessoasEscolaridade <- sum(frequenciaEscolaridade)   

CalculoPorcentagemEscolaridade <- prop.table(frequenciaEscolaridade/qtdPessoasEscolaridade)*100

tabelaEscolaridade <- data.frame( 
    Escolaridade = names(frequenciaEscolaridade),
    Quantidade = as.vector(frequenciaEscolaridade),
    Porcentagem = paste0(round(as.vector(CalculoPorcentagemEscolaridade), 2), "%")
)
tabelaEscolaridade <- rbind(
    tabelaEscolaridade,
    data.frame(
    Escolaridade = "Total",
    Quantidade = sum(frequenciaEscolaridade), 
    Porcentagem = "100%"
  )
)
View(tabelaEscolaridade)

frequenciaAtividade <- table(dados$`Setor de atividade`)
qtdPessoasAtividade <- sum(frequenciaAtividade)

calculoPorcentagemAtividade <- prop.table(frequenciaAtividade/qtdPessoasAtividade)*100

tabelaAtividade <- data.frame(
    Atividade = names(frequenciaAtividade),
    Quantidade = as.vector(frequenciaAtividade),
    Porcentagem = paste0(round(as.vector(calculoPorcentagemAtividade), 2), "%")
)

tabelaAtividade <- rbind(
    tabelaAtividade,
    data.frame(
    Atividade = "Total",
    Quantidade = sum(frequenciaAtividade), 
    Porcentagem = "100%"
    )
)
View(tabelaAtividade)

idade <- dados$`Idade (anos)`
kIdade <- 7

minIdade <- min(idade, na.rm = TRUE)
maxIdade <- max(idade, na.rm = TRUE)


amplitudeIdade <- maxIdade - minIdade


larguraClasseIdade <- ceiling(amplitudeIdade / kIdade)

limitesIdade <- seq(
  minIdade,
  maxIdade + larguraClasseIdade,
  by = larguraClasseIdade
)


classesIdade <- cut(
  idade,
  breaks = limitesIdade,
  right = FALSE,
  include.lowest = TRUE
)

frequenciaIdade <- table(classesIdade)
porcentagemIdade <- prop.table(frequenciaIdade) * 100

limitesInferiores <- head(limitesIdade, -1)
limitesSuperiores <- tail(limitesIdade, -1) - 1

nomesClassesIdade <- paste(
  limitesInferiores,
  limitesSuperiores,
  sep = " – "
)



tabelaIdade <- data.frame(
  FaixaEtaria = nomesClassesIdade,
  Quantidade = as.vector(frequenciaIdade),
  Porcentagem = paste0(
  round(as.vector(porcentagemIdade), 2),"%")
)

tabelaIdade <- rbind(
  tabelaIdade,
  data.frame(
    FaixaEtaria = "Total",
    Quantidade = sum(frequenciaIdade),
    Porcentagem = "100%"
  )
)
View(tabelaIdade)

renda <- dados$`Renda mensal (R$)`

minRenda <- min(renda, na.rm = TRUE)
maxRenda <- max(renda, na.rm = TRUE)

amplitudeRenda <- maxRenda - minRenda

kRenda <- 8
amplitudeClasseRenda <- ceiling(amplitudeRenda / kRenda / 100) * 100


limitesRenda <- seq(
  minRenda,
  maxRenda + amplitudeClasseRenda,
  by = amplitudeClasseRenda
)


classesRenda <- cut(
  renda,
  breaks = limitesRenda,
  right = FALSE,
  include.lowest = TRUE
)

frequenciaRenda <- table(classesRenda)
porcentagemRenda <- prop.table(frequenciaRenda) * 100



limitesInferiores <- head(limitesRenda, -1)
limitesSuperiores <- tail(limitesRenda, -1) - 1

nomesClassesRenda <- paste0(
  "R$ ",
  format(limitesInferiores, big.mark = ".", decimal.mark = ",", scientific = FALSE),
  " – R$ ",
  format(limitesSuperiores, big.mark = ".", decimal.mark = ",", scientific = FALSE)
)

tabelaRenda <- data.frame(
  FaixaSalarial= nomesClassesRenda,
  Quantidade = as.vector(frequenciaRenda),
  Porcentagem = paste0(
    round(as.vector(porcentagemRenda), 2),
    "%"
  )
)


tabelaRenda <- rbind(
  tabelaRenda,
  data.frame(
    FaixaSalarial = "Total",
    Quantidade = sum(frequenciaRenda),
    Porcentagem = "100%"
  )
)
View(tabelaRenda)

classesHora <- cut(
  dados$`Horas trabalhadas/semana`,
  breaks = c(30, 35, 40, 45),
  right = FALSE,
  include.lowest = TRUE
)

frequenciaHora <- table(classesHora)
porcentagemHora <- prop.table(frequenciaHora) * 100

tabelaHora <- data.frame(
  FaixaHora = names(frequenciaHora),
  Quantidade = as.vector(frequenciaHora),
  Porcentagem = paste0(round(as.vector(porcentagemHora), 2), "%")
)

tabelaHora <- rbind(
  tabelaHora,
  data.frame(
    FaixaHora = "Total",
    Quantidade = sum(frequenciaHora),
    Porcentagem = "100%"
  )
)


rendaPorSexo <- split(
  dados$`Renda mensal (R$)`,
  dados$Sexo
)

tabelaSexoRenda <- data.frame(
  Sexo = names(rendaPorSexo),
  Media = sapply(
    rendaPorSexo,
    mean,
    na.rm = TRUE
  ),
  DesvioPadrao = sapply(
    rendaPorSexo,
    sd,
    na.rm = TRUE
  )
)

tabelaSexoRenda$CV <- (
  tabelaSexoRenda$DesvioPadrao /
  tabelaSexoRenda$Media
) * 100

tabelaSexoRenda <- rbind(
  tabelaSexoRenda,
  data.frame(
    Sexo = "Total",
    Media = mean(
      dados$`Renda mensal (R$)`,
      na.rm = TRUE
    ),
    DesvioPadrao = sd(
      dados$`Renda mensal (R$)`,
      na.rm = TRUE
    ),
    CV = (
      sd(
        dados$`Renda mensal (R$)`,
        na.rm = TRUE
      ) /
      mean(
        dados$`Renda mensal (R$)`,
        na.rm = TRUE
      )
    ) * 100
  )
)


tabelaSexoRenda$Media <- round(
  tabelaSexoRenda$Media,
  2
)

tabelaSexoRenda$DesvioPadrao <- round(
  tabelaSexoRenda$DesvioPadrao,
  2
)

tabelaSexoRenda$CV <- round(
  tabelaSexoRenda$CV,
  2
)


names(tabelaSexoRenda) <- c(
  "Sexo",
  "Média da Renda (R$)",
  "Desvio-padrão (R$)",
  "CV (%)"
)



rownames(tabelaSexoRenda) <- NULL

View(tabelaSexoRenda)


rendaPorEscolaridade <- split(
  dados$`Renda mensal (R$)`,
  dados$Escolaridade
)


tabelaEscolaridadeRenda <- data.frame(
  Escolaridade = names(rendaPorEscolaridade),
  Media = sapply(
    rendaPorEscolaridade,
    mean,
    na.rm = TRUE
  ),
  DesvioPadrao = sapply(
    rendaPorEscolaridade,
    sd,
    na.rm = TRUE
  )
)


tabelaEscolaridadeRenda$CV <- (tabelaEscolaridadeRenda$DesvioPadrao /tabelaEscolaridadeRenda$Media) * 100


tabelaEscolaridadeRenda <- rbind(
  tabelaEscolaridadeRenda,
  data.frame(
    Escolaridade = "Total",
    Media = mean(
      dados$`Renda mensal (R$)`,
      na.rm = TRUE
    ),
    DesvioPadrao = sd(
      dados$`Renda mensal (R$)`,
      na.rm = TRUE
    ),
    CV = (
      sd(
        dados$`Renda mensal (R$)`,
        na.rm = TRUE
      ) /
      mean(
        dados$`Renda mensal (R$)`,
        na.rm = TRUE
      )
    ) * 100
  )
)


tabelaEscolaridadeRenda$Media <- round(
  tabelaEscolaridadeRenda$Media,
  2
)

tabelaEscolaridadeRenda$DesvioPadrao <- round(
  tabelaEscolaridadeRenda$DesvioPadrao,
  2
)

tabelaEscolaridadeRenda$CV <- round(
  tabelaEscolaridadeRenda$CV,
  2
)



names(tabelaEscolaridadeRenda) <- c(
  "Escolaridade",
  "Média da Renda (R$)",
  "Desvio-padrão (R$)",
  "CV (%)"
)



rownames(tabelaEscolaridadeRenda) <- NULL

View(tabelaEscolaridadeRenda)

rendaPorAtividade <- split(
  dados$`Renda mensal (R$)`,
  dados$`Setor de atividade`
)


tabelaAtividadeRenda <- data.frame(
  `Setor de atividade` = names(rendaPorAtividade),
  Media = sapply(
    rendaPorAtividade,
    mean,
    na.rm = TRUE
  ),
  DesvioPadrao = sapply(
    rendaPorAtividade,
    sd,
    na.rm = TRUE
  )
)


tabelaAtividadeRenda$CV <- (
  tabelaAtividadeRenda$DesvioPadrao /
  tabelaAtividadeRenda$Media
) * 100



tabelaAtividadeRenda <- rbind(
  tabelaAtividadeRenda,
  data.frame(
    `Setor de atividade` = "Total",
    Media = mean(
      dados$`Renda mensal (R$)`,
      na.rm = TRUE
    ),
    DesvioPadrao = sd(
      dados$`Renda mensal (R$)`,
      na.rm = TRUE
    ),
    CV = (
      sd(
        dados$`Renda mensal (R$)`,
        na.rm = TRUE
      ) /
      mean(
        dados$`Renda mensal (R$)`,
        na.rm = TRUE
      )
    ) * 100
  )
)



tabelaAtividadeRenda$Media <- round(
  tabelaAtividadeRenda$Media,
  2
)

tabelaAtividadeRenda$DesvioPadrao <- round(
  tabelaAtividadeRenda$DesvioPadrao,
  2
)

tabelaAtividadeRenda$CV <- round(
  tabelaAtividadeRenda$CV,
  2
)



names(tabelaAtividadeRenda) <- c(
  "Setor de atividade",
  "Média da Renda (R$)",
  "Desvio-padrão (R$)",
  "CV (%)"
)



rownames(tabelaAtividadeRenda) <- NULL


View(tabelaAtividadeRenda)

# Apenas os estilos
estilo <- tags$style(HTML("
  table.dataTable tbody tr:last-child td {
    font-weight: bold;
  }
"))

tabelaSexoDT <- datatable(
  tabelaSexo,
  caption = "Tabela 1 – Distribuição de frequência por Sexo",
  options = list(
    dom = "ft",
    ordering = TRUE
  ),
  rownames = FALSE
)




tabelaEscolaridadeDT <- datatable(
  tabelaEscolaridade,
  caption = "Tabela 2 – Distribuição de frequência por Escolaridade",
  options = list(
    dom = "ft",
    ordering = TRUE
  ),
  rownames = FALSE
)



tabelaAtividadeDT <- datatable(
  tabelaAtividade,
  caption = "Tabela 3 – Distribuição de frequência por Atividade",
  options = list(
    dom = "ft",
    ordering = TRUE
  ),
  rownames = FALSE
)


tabelaIdadeDT <- datatable(
  tabelaIdade,
  caption = "Tabela 4 – Distribuição de frequência por Faixa Etária",
  options = list(
    dom = "ft",
    ordering = TRUE
  ),
  rownames = FALSE
)


tabelaRendaDT <- datatable(
  tabelaRenda,
  caption = "Tabela 5 – Distribuição de frequência agrupada da Renda mensal",
  options = list(
    dom = "ft",
    ordering = TRUE
  ),
  rownames = FALSE
)


tabelaHorasDT <- datatable(
  tabelaHora,
  caption = "Tabela 6 – Distribuição de frequência agrupada das Horas trabalhadas por semana",
  options = list(
    dom = "ft",
    ordering = TRUE
  ),
  rownames = FALSE
)

tabelaSexoRendaDT <- datatable(
  tabelaSexoRenda,
  caption = "Tabela 7 – Distribuição de frequência por Sexo e Renda",
  options = list(
    dom = "ft",
    ordering = TRUE
  ),
  rownames = FALSE
)

tabelaEscolaridadeRendaDT <- datatable(
  tabelaEscolaridadeRenda,
  caption = "Tabela 8 – Distribuição de frequência por Escolaridade e Renda",
  options = list(
    dom = "ft",
    ordering = TRUE
  ),
  rownames = FALSE
)

tabelaAtividadeRendaDT <- datatable(
  tabelaAtividadeRenda,
  caption = "Tabela 9 – Distribuição de frequência por Setor de Atividade e Renda",
  options = list(
    dom = "ft",
    ordering = TRUE
  ),
  rownames = FALSE
)

#ABRIR NO NAVEGADOR
browsable(
  tagList(
    estilo,
    tabelaSexoDT,
    br(),
    tabelaEscolaridadeDT,
    br(),
    tabelaAtividadeDT,
    br(),
    tabelaIdadeDT,
    br(),
    tabelaRendaDT,
    br(),
    tabelaHorasDT,
    br(),
    tabelaSexoRendaDT,
    br(),
    tabelaEscolaridadeRendaDT,
    br(),
    tabelaAtividadeRendaDT
  )
)