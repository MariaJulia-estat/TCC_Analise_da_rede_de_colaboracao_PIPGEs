library(dplyr)
library(ggplot2)
library(countrycode)
library(igraph)
library(ggraph)
library(tidyr)  
library(stringr)  
library(stringi)  
library(purrr)  
library(tibble) 
library(bibliometrix)

#importar dados

# Arquivo CSV exportado do Dimensions
arquivo <- caminho.csv

dados <- read.csv(arquivo,head=TRUE, sep =",")

names(dados)
head(dados$Authors)
#dados$AU <- dados$Authors

# 2. Converter o CSV para dataframe bibliométrico
dados_biblio <- convert2df(file = arquivo, 
                           dbsource = "dimensions", 
                           format = "csv")

#Filtra quadrienio
dados_quadrienio <- dados_biblio %>% 
  filter(PY>= 2022 & PY<= 2025)



#Evolução base completa
table(dados_biblio$PY)
anos <- as.data.frame(table(dados_biblio$PY))
colnames(anos) <- c("Ano", "Artigos")


ggplot(anos, aes(x = as.numeric(as.character(Ano)), y = Artigos)) +
  
  # área cinza abaixo da linha
  geom_area(
    fill = "gray95",
    alpha = 1
  ) +
  
  # linha preta fina
  geom_line(
    color = "black",
    linewidth = 0.4
  ) +
  
  labs(
    title = "", #Produção Científica ao Longo dos Anos
    x = "Ano",
    y = "Quantidade de Artigos"
  ) +
  
  # mostrar TODOS os anos
  scale_x_continuous(
    breaks = seq(
      min(as.numeric(as.character(anos$Ano))),
      max(as.numeric(as.character(anos$Ano))),
      by = 2
    ),
    minor_breaks = seq(
      min(as.numeric(as.character(anos$Ano))),
      max(as.numeric(as.character(anos$Ano))),
      by = 1
    )
  ) +
  
  theme_minimal() +
  
  theme(
    
    # fundo igual da imagem
    panel.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    # grades cinza claras
    panel.grid.major = element_line(
      color = "gray85",
      linewidth = 0.4
    ),
    
    panel.grid.minor = element_line(
      color = "gray90",
      linewidth = 0.3
    ),
    
    # anos na vertical
    axis.text.x = element_text(
      angle = 90,
      vjust = 0.5,
      hjust = 1,
      size = 12
    ),
    
    # texto menor igual da imagem
    axis.text.y = element_text(size = 12),
    
    axis.title = element_text(size = 10),
    
    plot.title = element_text(
      hjust = 0.5,
      size = 12
    )
  )



#citações
citacoes_ano <- dados_biblio %>%
  mutate(PY = as.integer(PY), TC = as.numeric(TC)) %>%
  filter(!is.na(PY), !is.na(TC)) %>%
  group_by(PY) %>%
  summarise(Citations = mean(TC), .groups = "drop")

ggplot(citacoes_ano, aes(x = PY, y = Citations)) +
  geom_area(fill = "gray90") +
  geom_line(color = "black", linewidth = 0.4) +
  scale_x_continuous(
    breaks = seq(min(citacoes_ano$PY), max(citacoes_ano$PY), by = 2),
    minor_breaks = seq(min(citacoes_ano$PY), max(citacoes_ano$PY), by = 1)
  ) +
  scale_y_continuous(
    breaks = seq(0, 200, by = 25),
    limits = c(0, 200)
  ) +
  labs(
    title = "Média de citações por ano de publicação",
    x = "Ano",
    y = "Média de citações"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0, size = 15),
    axis.text.x = element_text(angle = 90, vjust = 0.5, size = 12),
    axis.text.y = element_text(size = 12),
    panel.border = element_blank(),
    axis.line = element_line(color = "black"),
    panel.grid.major = element_line(color = "gray90", linewidth = 0.3),
    panel.grid.minor = element_line(color = "gray94", linewidth = 0.2)
  )



#Países

# criar rede de países
rede_paises <- biblioNetwork(
  dados_quadrienio,
  analysis = "collaboration",
  network = "countries", #usa AU_CO
  sep = ";"
)

#nomes dos paises
paises <- rownames(rede_paises)

#deixar os países em portugues
paises_pt <- countrycode(
  paises,
  origin = "country.name",
  destination = "cldr.short.pt"
)

# manter nome original caso não encontre tradução
paises_pt[is.na(paises_pt)] <- paises[is.na(paises_pt)]


tabela_paises <- data.frame(
  ingles = paises,
  portugues = paises_pt
)


#Substituir nomes na rede
rownames(rede_paises) <- paises_pt
colnames(rede_paises) <- paises_pt

#salva a matriz
write.table(
  as.matrix(rede_paises),
  file = caminho.txt,
  sep = ";",
  row.names = TRUE,
  col.names = NA,
  quote = FALSE
)


#lê a matriz
matriz_paises <- read.table(
  "caminho.txt",
  header = TRUE,
  sep = ";",
  row.names = 1,       # primeira coluna vira o nome das linhas
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# Converter para matriz e alinhar as colunas à ordem dos países nas linhas
A <- as.matrix(matriz_paises)
A <- A[, rownames(A), drop = FALSE]

# Criar o grafo de colaboração entre países
grafo_paises <- graph_from_adjacency_matrix(
  A,
  mode = "undirected",
  weighted = TRUE,
  diag = FALSE
)


#plotar com os vertices pesos
publicacoes <- diag(as.matrix(matriz_paises))[
  match(V(grafo_paises)$name, rownames(matriz_paises))
]

set.seed(123)
V(grafo_paises)$tamanho <- publicacoes
V(grafo_paises)$rotulo <- paste0(
  toupper(substr(V(grafo_paises)$name, 1, 1)),
  substring(V(grafo_paises)$name, 2)
)

set.seed(78)
layout_paises <- layout_with_fr(
  grafo_paises,
  weights = NA, 
  niter = 1200, #primeiro doi 500
  grid = "nogrid"
)

set.seed(123)
ggraph(
  grafo_paises,
  layout = "manual",
  x = layout_paises[, 1],
  y = layout_paises[, 2]
) +
  geom_edge_link(  #se quiser aresta com peso, tem que alterar essa parte
    colour = "gray50",
    alpha = 0.35,
    width = 0.5
  ) +
  geom_node_point(
    aes(size = tamanho),
    colour = "lightblue"
  ) +
  scale_size_continuous(
    range = c(3, 20),
    name = "none"
  ) +
  geom_node_text(
    aes(label = rotulo),
    repel = TRUE,
    size = 5,
    box.padding = 0.4,
    point.padding = 0.05,
    force = 1,
    force_pull = 4,
    max.overlaps = Inf,
    max.time = 5,
    seed = 123
  ) +
  theme_void() +
  theme(plot.margin = margin(5, 5, 5, 5),legend.position = "none")



# matriz 0 e 1, sem loops
diag(matriz_paises) <- 0

matriz_adjacencia <- ifelse(matriz_paises > 0, 1, 0)

# Manter os nomes dos países
rownames(matriz_adjacencia) <- rownames(matriz_paises)
colnames(matriz_adjacencia) <- colnames(matriz_paises)


dim(matriz_adjacencia) # 31 x 31
isSymmetric(matriz_adjacencia) #é simetrica

library(igraph)
g_paises_adj <- graph_from_adjacency_matrix(
  matriz_adjacencia,
  mode = "undirected", #não direcionada
  weighted = NULL, #não ponderado
  diag = FALSE #sem diagonal
)


###############################################################################
#INSTITUIÇÔES
###############################################################################
#Tratamento
# Função para separar os instituicoes sem separar suas instituições
separar_instituicoes <- function(texto) {
  
  # Tratar registros sem informação
  if (is.na(texto) || !nzchar(trimws(texto))) {
    return(NA_character_)
  }
  
  # Separar o texto em caracteres
  caracteres <- strsplit(texto, "", fixed = TRUE)[[1]]
  
  # Identificar quando estamos dentro ou fora dos parênteses
  profundidade <- cumsum(
    as.integer(caracteres == "(") -
      as.integer(caracteres == ")")
  )
  
  # Localizar os ";" que estão fora dos parênteses
  cortes <- which(caracteres == ";" & profundidade == 0)
  
  # Definir o início e o fim do registro de cada autor
  inicios <- c(1L, cortes + 1L)
  finais <- c(cortes - 1L, nchar(texto))
  
  # Retornar um registro por autor
  trimws(substring(texto, inicios, finais))
}


# Criar uma tabela mantendo a identificação do artigo
tabela_registros <- dados_quadrienio %>%
  transmute(
    id_artigo = trimws(UT),
    registro = lapply(Authors.Affiliations, separar_instituicoes)
  ) %>%
  unnest_longer(registro)

#separar o nome do autor e suas instituições em duas colunas
tabela_instituicoes <- tabela_registros %>%
  mutate(
    # Extrair o nome que aparece antes do primeiro parêntese
    AF = str_trim(str_extract(registro, "^[^(]+")),
    
    # Extrair o conteúdo entre o primeiro e o último parêntese
    Instituicao = str_match(
      registro,
      "^[^(]*\\(([\\s\\S]*)\\)\\s*$"
    )[, 2]
  ) %>%
  # Separar as instituições de um mesmo autor em linhas diferentes
  separate_rows(Instituicao, sep = ";") %>%
  mutate(
    # Remover espaços no início e no fim
    Instituicao = str_trim(Instituicao),
    
    # Indicar como NA as instituições não informadas
    Instituicao = na_if(Instituicao, "")
  ) %>%
  select(id_artigo, AF, Instituicao) %>%
  distinct()


sum(is.na(tabela_instituicoes$Instituicao))
#58 instituicoes nao informaram a instituição em determinado artigo


#PADRONIZAR
lista_instituicoes <- tabela_instituicoes %>%
  # Retirar instituições não informadas
  filter(!is.na(Instituicao), Instituicao != "") %>%
  
  # Manter apenas os nomes distintos
  distinct(Instituicao) %>%
  
  # Colocar em ordem alfabética
  arrange(Instituicao)


#ver os que retornam email- veio errado na hora de separar
registros_email <- tabela_instituicoes %>%
  filter(str_detect(Instituicao, fixed("@"))) %>%
  arrange(AF, id_artigo)

# Ver todas as afiliações dos instituicoes com registros de e-mail,
# mantendo os mesmos artigos
conferencia_email <- tabela_instituicoes %>%
  semi_join(
    registros_email %>% distinct(id_artigo, AF),
    by = c("id_artigo", "AF")
  ) %>%
  arrange(id_artigo, AF, Instituicao)

unique(conferencia_email$id_artigo)
setequal(conferencia_email$id_artigo, c("PUB.1184972694", "PUB.1183929093", "PUB.1173855266", "PUB.1146085662") )

tabela_instituicoes_limpa <- tabela_instituicoes %>%
  # Remover as linhas de e-mail dos artigos que conferi
  # Manter as linhas com NA
  filter(
    is.na(Instituicao) |
      !(id_artigo %in% c("PUB.1184972694", "PUB.1183929093", "PUB.1173855266", "PUB.1146085662") &
          str_detect(Instituicao, fixed("@")))
  )

# Conferir se ainda existem registros com e-mail
sum(str_detect(tabela_instituicoes_limpa$Instituicao, fixed("@")),na.rm = TRUE)
sum(is.na(tabela_instituicoes_limpa$Instituicao)) #58

# Arrumei manualmente
# Criar uma chave para comparar os nomes:
normalizar_instituicao <- function(x) {
  x %>%
    str_replace_all(fixed("∼"), "") %>% #tira ~ ex: São=Sao
    stri_trans_general("Latin-ASCII") %>% #tira todos os acentos
    str_to_upper() %>% #coloca tudo em maiúscula
    str_squish() #remove espaços
}

# Monta o dicionário a partir dos nomes existentes
dicionario_instituicoes <- tabela_instituicoes_limpa %>%
  distinct(Instituicao) %>%
  mutate(
    chave = normalizar_instituicao(Instituicao),
    
    # Identificar situações em que não é seguro atribuir uma instituição
    Motivo_revisao = case_when(
      str_detect(
        chave,
        "PIPGES|INTER.?INSTITUTIONAL.*STATISTICS"
      ) ~ "Afiliação conjunta UFSCar–USP: definir o tratamento",
      
      chave == "UNIVERSITY OF SAO CARLOS" ~
        "Confirmar se corresponde à UFSCar",
      
      chave == "FEDERAL UNIVERSITY OF TECHNOLOGY" ~
        "Nome incompleto: confirmar qual instituição",
      
      str_detect(chave, "^CAMPUS OF RUSSAS") ~
        "Campus sem o nome da instituição",
      
      str_detect(
        chave,
        "^DEPARTAMENTO DE MATEMATICAS, FACULTAD DE CIENCIAS BASICAS"
      ) ~ "Departamento sem o nome da instituição",
      
      str_detect(
        chave,
        "^DEPARTMENT OF STATISTICS, WASHINGTON LUIS HIGHWAY"
      ) ~ "Departamento e endereço sem o nome da instituição",
      
      str_detect(
        chave,
        "^INSTITUTE OF MATHEMATICS AND COMPUTER SCIENCES, AVENIDA"
      ) ~ "Instituto e endereço sem universidade explícita",
      
      str_detect(
        chave,
        "^INSTITUTE OF MATHEMATICS AND STATISTICS, RUA"
      ) ~ "Instituto e endereço sem universidade explícita",
      
      str_detect(
        chave,
        "POSTGRADUATE PROGRAM.*UNIVERSITY OF PARAIBA"
      ) ~ "Confirmar a universidade: federal ou estadual",
      
      chave == "INSTITUTOS NACIONAIS DE CIENCIA E TECNOLOGIA" ~
        "Designação genérica: identificar o instituto",
      
      str_detect(chave, "^MODE COLLABORATION") ~
        "Colaboração: definir se deve ser um vértice institucional",
      
      TRUE ~ NA_character_
    ),
    
    # Começar mantendo o nome recebido
    Instituicao_padronizada = Instituicao
  )
# Aplicar o dicionário à tabela de instituicoes e instituições
tabela_instituicoes_padronizada <-
  tabela_instituicoes_limpa %>%
  rename(Instituicao_original = Instituicao) %>%
  left_join(
    dicionario_instituicoes %>%
      select(
        Instituicao_original = Instituicao,
        Instituicao_padronizada,
        Motivo_revisao
      ),
    by = "Instituicao_original"
  ) %>%
  rename(Instituicao = Instituicao_padronizada)

# Localizar os registros com nomes pendentes
conferencia_pendencias <-
  tabela_instituicoes_padronizada %>%
  filter(!is.na(Motivo_revisao)) %>%
  select(
    id_artigo,
    AF,
    Instituicao_original,
    Motivo_revisao
  ) %>%
  distinct() %>%
  
  # Acrescentar título, DOI e afiliação completa do artigo
  left_join(
    dados_quadrienio %>%
      transmute(
        id_artigo = trimws(UT),
        Titulo = TI,
        DOI = DI,
        Afiliacao_completa = C1
      ),
    by = "id_artigo"
  )


conferencia_pendencias %>%
  filter(
    str_detect(
      normalizar_instituicao(Instituicao_original),
      "UNIVERSITY OF SAO CARLOS|FEDERAL UNIVERSITY OF TECHNOLOGY"
    )
  ) %>%
  print(width = Inf)
#é o mesmo

##############################CODIGO ATUALIZADO (com as regras que ficaram na pendencia)
# padrão à esquerda e nome padronizado à direita
regras <- c(
  "UNIVERSITY OF APPLIED SCIENCES ASCHAFFENBURG|ASCHAFFENBURG UNIVERSITY OF APPLIED SCIENCES" =
    "ASCHAFFENBURG UNIVERSITY OF APPLIED SCIENCES",
  
  "FEDERAL UNIVERSITY OF SAO CARLOS|\\bUFSCAR\\b" =
    "FEDERAL UNIVERSITY OF SÃO CARLOS",
  
  "UNIVERSITY OF SAO PAULO|UNIVERSIDADE DE SAO PAULO|\\bUSP\\b" =
    "UNIVERSIDADE DE SÃO PAULO",
  
  "FEDERAL UNIVERSITY OF PERNAMBUCO|\\bUFPE\\b" =
    "FEDERAL UNIVERSITY OF PERNAMBUCO",
  
  "UNIVERSITY OF BRASILIA|\\bUNB\\b" =
    "UNIVERSITY OF BRASÍLIA",
  
  "FEDERAL UNIVERSITY OF LAVRAS|\\bUFLA\\b" =
    "FEDERAL UNIVERSITY OF LAVRAS",
  
  "STATE UNIVERSITY OF MARINGA|\\bUEM\\b" =
    "STATE UNIVERSITY OF MARINGÁ",
  
  "FEDERAL INSTITUTE OF EDUCATION, SCIENCE AND TECHNOLOGY OF GOIAS|FEDERAL INSTITUTE OF GOIAS" =
    "FEDERAL INSTITUTE OF GOIÁS",
  
  "FUNDACAO GETULIO VARGAS|\\bFGV EPGE\\b" =
    "FUNDAÇÃO GETULIO VARGAS",
  
  "^BAT ECO" =
    "BAT ECO-INTERACTIONS PROJECT",
  
  "^BIONEXO\\b" =
    "BIONEXO",
  
  "^BRCARBON\\b" =
    "BRCARBON",
  
  "^CENTAI INSTITUTE\\b" =
    "CENTAI INSTITUTE",
  
  "BOA VISTA SCPC" =
    "BOA VISTA SCPC",
  
  "^EXPERIAN LATAM DATALAB\\b" =
    "EXPERIAN LATAM DATALAB",
  
  "^GMTO CORPORATION\\b" =
    "GMTO CORPORATION",
  
  "^INSTITUTO AQUALIE\\b" =
    "INSTITUTO AQUALIE",
  
  "^CENTRO DI ATENEO DI STUDI E ATTIVITA SPAZIALI" =
    "CENTRO DI ATENEO DI STUDI E ATTIVITÀ SPAZIALI GIUSEPPE COLOMBO",
  
  "^EUROPEAN CENTER FOR LIVING TECHNOLOGIES" =
    "EUROPEAN CENTER FOR LIVING TECHNOLOGIES",
  
  "KOREA INSTITUTE OF ENERGY TECHNOLOGY" =
    "KOREA INSTITUTE OF ENERGY TECHNOLOGY",
  
  "^LABORATOIRE DE PHYSIQUE DE CLERMONT AUVERGNE" =
    "LABORATOIRE DE PHYSIQUE DE CLERMONT AUVERGNE",
  
  "^INTERDISCIPLINARY LABORATORY OF SOCIAL STATISTICS" =
    "INTERDISCIPLINARY LABORATORY OF SOCIAL STATISTICS",
  
  "^MILLENNIUM NUCLEUS CENTER FOR THE DISCOVERY OF STRUCTURES IN COMPLEX DATA" =
    "MILLENNIUM NUCLEUS CENTER FOR THE DISCOVERY OF STRUCTURES IN COMPLEX DATA",
  
  "^MILLENNIUM NUCLEUS ON INTERGENERATIONAL MOBILITY" =
    "MILLENNIUM NUCLEUS ON INTERGENERATIONAL MOBILITY: FROM MODELLING TO POLICY (MOVI)",
  
  "^OXFORD BIG DATA INSTITUTE" =
    "OXFORD BIG DATA INSTITUTE",
  
  "^RESEARCH CENTER FOR BIOMEDICAL TECHNOLOGIES AND ROBOTICS" =
    "RESEARCH CENTER FOR BIOMEDICAL TECHNOLOGIES AND ROBOTICS, INSTITUTE FOR ADVANCED MEDICAL TECHNOLOGIES",
  
  "^RUBIN OBSERVATORY PROJECT OFFICE" =
    "RUBIN OBSERVATORY PROJECT OFFICE",
  
  "^SERASA EXPERIAN\\b" =
    "SERASA EXPERIAN",
  
  "^SOCIOAMBIENTAL CONSULTORES ASSOCIADOS" =
    "SOCIOAMBIENTAL CONSULTORES ASSOCIADOS LTDA",
  
  "^SOTERIX MEDICAL\\b" =
    "SOTERIX MEDICAL",
  
  "^SOUND SOLUTIONS FOR SUSTAINABLE SCIENCE" =
    "SOUND SOLUTIONS FOR SUSTAINABLE SCIENCE",
  
  "^TRUSTLY\\b" =
    "TRUSTLY",
  
  "^UNIFATICE\\b" =
    "UNIFATICE - CENTRO UNIVERSITÁRIO (POLO DE CAMPINA GRANDE - PB)",
  
  "^UNIVERSAL SCIENTIFIC EDUCATION AND RESEARCH NETWORK" =
    "UNIVERSAL SCIENTIFIC EDUCATION AND RESEARCH NETWORK"
)

# Montar o dicionário a partir dos nomes existentes
dicionario_instituicoes <- tabela_instituicoes_limpa %>%
  distinct(Instituicao) %>%
  mutate(
    chave = normalizar_instituicao(Instituicao),
    
    # Aplicar as confirmações específicas antes das regras gerais
    nome_confirmado = case_when(
      # Manter o PIPGEs como uma afiliação conjunta
      str_detect(
        chave,
        "PIPGES|INTER.?INSTITUTIONAL.*STATISTICS"
      ) ~ "UFSCAR/USP",
      
      # Registros confirmados como UFSCar
      chave == "UNIVERSITY OF SAO CARLOS" |
        str_detect(
          chave,
          "^DEPARTMENT OF STATISTICS, WASHINGTON LUIS"
        ) ~ "FEDERAL UNIVERSITY OF SÃO CARLOS",
      
      # Nome solicitado para o campus
      str_detect(chave, "^CAMPUS OF RUSSAS") ~
        "CAMPUS OF RUSSAS-CEARÁ",
      
      # Nome solicitado para a afiliação ao programa da Paraíba
      str_detect(
        chave,
        "^POSTGRADUATE PROGRAM IN DECISION METHODS AND HEALTH"
      ) ~ "UNIVERSITY OF PARAIBA",
      
      # Registros de Espanha e Itália confirmados como Luleå
      str_detect(
        chave,
        "^MODE COLLABORATION,\\s*(SPAIN|ITALY)\\s*$"
      ) ~ "LULEÅ UNIVERSITY OF TECHNOLOGY",
      
      # Registros confirmados como USP
      chave == "FEDERAL UNIVERSITY OF TECHNOLOGY" |
        str_detect(
          chave,
          "^INSTITUTE OF MATHEMATICS AND COMPUTER SCIENCES, AVENIDA"
        ) |
        str_detect(
          chave,
          "^INSTITUTE OF MATHEMATICS AND STATISTICS, RUA"
        ) ~ "UNIVERSIDADE DE SÃO PAULO",
      
      # Registro confirmado como UFV
      chave == "INSTITUTOS NACIONAIS DE CIENCIA E TECNOLOGIA" ~
        "UNIVERSIDADE FEDERAL DE VIÇOSA",
      
      chave == "DEPARTAMENTO DE MATEMATICAS, FACULTAD DE CIENCIAS BASICAS, ANTOFAGASTA, CHILE" ~
        "UNIVERSIDADE DE ANTOFAGASTA",
      
      TRUE ~ NA_character_
    ),
    
    # Manter apenas a pendência ainda não identificada
    Motivo_revisao = case_when(
      !is.na(nome_confirmado) ~ NA_character_,
      str_detect(
        chave,
        "^DEPARTAMENTO DE MATEMATICAS, FACULTAD DE CIENCIAS BASICAS"
      ) ~ "Instituição não identificada: mantido o texto original",
      
      TRUE ~ NA_character_
    ),
    
    # Usar o nome confirmado ou, por enquanto, manter o original
    Instituicao_padronizada = coalesce(
      nome_confirmado,
      Instituicao
    )
  )

# Aplicar as regras gerais somente aos registros:
# sem confirmação específica e sem pendência
for (i in seq_along(regras)) {
  
  corresponde <- with(
    dicionario_instituicoes,
    !is.na(chave) &
      is.na(nome_confirmado) &
      is.na(Motivo_revisao) &
      str_detect(chave, names(regras)[i])
  )
  
  # Manter o Hospital das Clínicas como instituição própria
  corresponde <- corresponde &
    !coalesce(
      str_detect(
        dicionario_instituicoes$chave,
        "^HOSPITAL DAS CLINICAS"
      ),
      FALSE
    )
  
  # Substituir os nomes que correspondem à regra
  dicionario_instituicoes$Instituicao_padronizada[corresponde] <-
    unname(regras[i])
}

# Retirar a coluna auxiliar das confirmações
dicionario_instituicoes <- dicionario_instituicoes %>%
  select(-nome_confirmado)

# Aplicar o dicionário à tabela de instituicoes e instituições
# Preservar o nome original para permitir conferência
tabela_instituicoes_padronizada <-
  tabela_instituicoes_limpa %>%
  rename(Instituicao_original = Instituicao) %>%
  left_join(
    dicionario_instituicoes %>%
      select(
        Instituicao_original = Instituicao,
        Instituicao = Instituicao_padronizada,
        Motivo_revisao
      ),
    by = "Instituicao_original"
  ) %>%
  distinct()

# Mostrar os nomes que foram alterados
alteracoes <- dicionario_instituicoes %>%
  filter(
    !is.na(Instituicao),
    Instituicao != Instituicao_padronizada
  ) %>%
  select(Instituicao, Instituicao_padronizada) %>%
  arrange(Instituicao)


# Mostrar a pendência restante
pendencias <- dicionario_instituicoes %>%
  filter(!is.na(Motivo_revisao)) %>%
  select(Instituicao, Motivo_revisao)

# Criar a tabela final sem repetir o mesmo par autor–instituição
# dentro de cada artigo
tabela_instituicoes_rede <-
  tabela_instituicoes_padronizada %>%
  distinct(id_artigo, AF, Instituicao)

# Conferir todos os nomes após a padronização
lista_instituicoes_padronizadas <- tabela_instituicoes_rede %>%
  filter(!is.na(Instituicao)) %>%
  distinct(Instituicao) %>%
  arrange(Instituicao)

# Reunir as instituições de cada artigo
instituicoes_por_artigo <- tabela_instituicoes_rede %>%
  filter(!is.na(Instituicao), Instituicao != "") %>%
  
  # Cada instituição aparece apenas uma vez por artigo
  distinct(id_artigo, Instituicao) %>%
  
  group_by(id_artigo) %>%
  summarise(
    Instituicoes = paste(Instituicao, collapse = ";"),
    .groups = "drop"
  )

# Criar uma cópia da base original pra alterar
dados_rede_instituicoes <- dados_quadrienio

# Preencher AU_UN respeitando o identificador de cada artigo
dados_rede_instituicoes$AU_UN <-
  instituicoes_por_artigo$Instituicoes[
    match(
      trimws(dados_rede_instituicoes$UT),
      instituicoes_por_artigo$id_artigo
    )
  ]


# Criar a matriz ponderada de colaboração entre instituições
matriz_instituicoes <- biblioNetwork(
  dados_rede_instituicoes,
  analysis = "collaboration",
  network = "universities",
  sep = ";"
)

# Converter para matriz
matriz_instituicoes <- as.matrix(matriz_instituicoes)

# Retirar as ligações de cada instituição com ela mesma
diag(matriz_instituicoes) <- 0

# Conferir o número de instituições
nrow(matriz_instituicoes) #203

# Conferir uma parte da matriz
matriz_instituicoes[
  seq_len(min(5, nrow(matriz_instituicoes))),
  seq_len(min(5, ncol(matriz_instituicoes)))
]

# Criar a rede ponderada
g_instituicoes <- graph_from_adjacency_matrix(
  matriz_instituicoes,
  mode = "undirected",
  weighted = TRUE,
  diag = FALSE
)

set.seed(78)
layout_instituicoes <- layout_with_fr(
  g_instituicoes,
  niter = 500
)

par(mar = c(0, 0, 0, 0))
set.seed(123)
plot(
  g_instituicoes,
  layout = layout_instituicoes,
  vertex.size = 5,
  # vertex.color = "lightblue",
  vertex.color = ifelse(
    V(g_instituicoes)$name %in% c(
      "UNIVERSIDADE DE SÃO PAULO",
      "FEDERAL UNIVERSITY OF SÃO CARLOS"
    ),
    "red",
    "lightblue"
  ),
  vertex.frame.color = NA,
  
  # Mostrar apenas os nomes da USP e da UFSCar
  vertex.label = ifelse(
    V(g_instituicoes)$name == "UNIVERSIDADE DE SÃO PAULO",
    "USP",
    ifelse(
      V(g_instituicoes)$name == "FEDERAL UNIVERSITY OF SÃO CARLOS",
      "UFSCar",
      ""
    )
  ),
  vertex.label.cex = 0.8,
  vertex.label.color = "black",
  vertex.label.dist = 1,
  # edge.width = sqrt(E(g_instituicoes)$weight),
  # edge.color = "grey60",
  edge.width = 0.5,
  edge.color = grDevices::adjustcolor("gray50", alpha.f = 0.35),
  main = ""
)

matriz_adjacencia_univ <- 1L * (matriz_instituicoes > 0)
diag(matriz_adjacencia_univ) <- 0


g_instituicoes_adj <- graph_from_adjacency_matrix(
  matriz_adjacencia_univ,
  mode = "undirected",
  weighted = NULL,
  diag = FALSE
)

#fazer medidas de centralidade 

##############################################################################
# AUTORES
##############################################################################

# Fazer a rede de acordo com o AF (nome completo)
rede_autores <- biblioNetwork(
  dplyr::mutate(dados_quadrienio, AU = AF),
  analysis = "collaboration",
  network = "authors",
  sep = ";"
)
rede_autores


matriz_autores_AF <- as.matrix(rede_autores)
dim(matriz_autores_AF) #613X613
# Quantidade de publicações (diagonal da matriz)
num_publicacoes <- diag(matriz_autores_AF)

tabela_autores_qtd <- data.frame(
  Autor = names(num_publicacoes),
  Publicacoes = num_publicacoes
)

tabela_autores_qtd <- tabela_autores_qtd[order(-tabela_autores_qtd$Publicacoes), ] # Ordenar do maior para o menor


# Padronização de autores (AU) a partir das variações do nome completo (AF)
#
# Ideia: cada AF vira uma lista de "tokens" (palavras sem acento, maiúsculas,
# sem partículas tipo DE/DA/DOS). Um nome curto "se encaixa" em um nome mais
# completo quando TODOS os seus tokens aparecem no nome completo, sem importar
# se estão no sobrenome ou no nome. Iniciais também encaixam:
#
#   ROMERO, MARIA JULIA GREGORIO   -> nome completo (representante do grupo)
#   GREGORIO ROMERO, MARIA JULIA   -> mesmos tokens, entra no grupo
#   ROMERO, M.J.G                 -> M = MARIA, J = JULIA, G = GREGORIO, entra no grupo
#   ROMERO, MJG                   -> "MJG" tratado como iniciais coladas, entra no grupo
#
# Todos do grupo recebem o MESMO AU padronizado.


# 1) Tabela de autores
tabela_autores <- dados_quadrienio %>%  
  select(AF, AU) %>% 
  separate_rows(AF, AU, sep = ";") %>%  
  mutate(  
    AF = trimws(AF),  
    AU = trimws(AU)  
  ) %>%  
  filter(  
    !is.na(AF), AF != "",  
    !is.na(AU), AU != "" 
  ) %>%  
  distinct(AF, AU) %>%  # Mantém uma ocorrência de cada combinação exata de AF e AU.
  arrange(AF)  

# 2) Tratamento
particulas <- c("DE", "DA", "DO", "DAS", "DOS", "DEL", "DI", "DU",  
                "LA", "LE", "VAN", "VON", "DER", "DEN")  

normaliza_nome <- function(x) {  # Define a preparação de texto usada na comparação.
  x %>%  
    stri_trans_general("Latin-ASCII") %>%  # sem acento.
    str_to_upper() %>%  # letras em maiúsculas
    str_replace_all("[^A-Z ]", " ") %>%  # Troca pontuação e outros caracteres por espaços.
    str_squish()  # Reduz espaços repetidos e retira espaços das extremidades.
}  

tokeniza <- function(x) {  # Separa o nome em partes, preservando palavras e iniciais repetidas.
  map(str_split(normaliza_nome(x), " "),  # Prepara cada nome e separa suas partes pelos espaços.
      ~ .x[!(.x %in% c(particulas, ""))])  # Retira apenas partículas e vazios; C C C continua com três letras C.
}


# 3) Regra de encaixe: o nome `curto` cabe no nome `longo`?
#    - token com 4+ letras: precisa existir igual no nome longo
#    - token de 2-3 letras: igual, OU iniciais coladas (FA = F + A)
#    - token de 1 letra: inicial de algum token ainda não usado do nome longo
#    - pelo menos 1 token completo (2+ letras) precisa bater igual (âncora)

encaixa <- function(curto, longo) {  # Verifica se todas as partes do nome avaliado cabem na referência.
  usados <- rep(FALSE, length(longo))  # Marca inicialmente todas as partes da referência como livres.
  
  # 1) casamentos exatos (tokens com 2+ letras)
  completos <- curto[nchar(curto) >= 2]  # Seleciona partes com pelo menos duas letras para tentar igualdade exata.
  sobra     <- character(0)  # Prepara uma lista de partes sem correspondência exata.
  n_exatos  <- 0L  # Inicia em zero a contagem de correspondências exatas.
  for (t in completos) {  # Avalia cada parte com duas ou mais letras.
    pos <- which(longo == t & !usados)  # Procura uma parte igual e ainda livre na referência.
    if (length(pos) > 0) {  # Verifica se encontrou alguma correspondência exata.
      usados[pos[1]] <- TRUE  # Reserva a primeira parte encontrada, impedindo seu uso novamente.
      n_exatos <- n_exatos + 1L  # Conta mais uma correspondência exata.
    } else {  # Define o que fazer quando a condição anterior não é atendida.
      sobra <- c(sobra, t)  # Guarda a parte não encontrada para avaliar se pode representar iniciais.
    }  # Encerra o bloco de instruções ou a definição acima.
  }  # Encerra o bloco de instruções ou a definição acima.
  if (n_exatos == 0L) return(FALSE)  # Recusa a associação se não há ao menos uma parte exata de duas ou mais letras.
  
  # 2) o que sobrou só pode ser iniciais coladas (2-3 letras)
  if (any(nchar(sobra) > 3)) return(FALSE)  # Recusa palavra com quatro ou mais letras que não encontrou igualdade.
  iniciais <- c(curto[nchar(curto) == 1],  # Reúne todas as iniciais isoladas, sem retirar repetições.
                unlist(strsplit(sobra, "")))  # Acrescenta as letras das sequências restantes de duas ou três letras.
  
  # 3) cada inicial precisa casar com a primeira letra de um token livre
  for (ini in iniciais) {  # Confere uma inicial de cada vez, incluindo iniciais repetidas.
    pos <- which(substr(longo, 1, 1) == ini & !usados)  # Procura palavra livre na referência que comece com a inicial.
    if (length(pos) == 0) return(FALSE)  # Recusa quando falta uma palavra livre para alguma inicial.
    usados[pos[1]] <- TRUE  # Reserva a primeira parte encontrada, impedindo seu uso novamente.
  }  # Encerra o bloco de instruções ou a definição acima.
  TRUE  # Aceita a compatibilidade após todas as verificações.
}  # Encerra o bloco de instruções ou a definição acima.


# 4) Agrupamento
#    - processa dos nomes mais completos para os mais curtos
#    - nome que não cabe em nenhum grupo vira representante de um grupo novo
#    - nome que cabe em UM grupo entra nele
#    - nome que cabe em VÁRIOS grupos entra no que melhor se encaixa:
#        1º) grupo que já tenha o mesmo AU abreviado
#        2º) grupo com mais variações
#      e fica marcado como "agrupado_ambiguo" para você poder conferir

agrupar_nomes <- function(tab, min_tokens = 2) {  # Define o agrupamento; exige ao menos duas partes distintas para tentar associações.
  
  aus_por_af <- tab %>%  # Começa a reunir as abreviações associadas a cada AF.
    group_by(AF) %>%  # Analisa separadamente cada forma original de AF.
    summarise(aus = list(unique(normaliza_nome(AU))), .groups = "drop")  # Guarda AUs normalizados sem repetição para o desempate de ambiguidades.
  
  nomes <- aus_por_af %>%  # Cria uma linha de trabalho para cada AF.
    mutate(tokens   = tokeniza(AF),  # Guarda as partes do AF preservando repetições.
           n_tok    = lengths(tokens),  # Conta as partes, incluindo repetições preservadas.
           n_letras = map_int(tokens, ~ sum(nchar(.x)))) %>%  # Soma as letras de todas as partes de cada nome.
    arrange(desc(n_letras), desc(n_tok), AF)  # Analisa primeiro mais letras, depois mais partes e, por fim, a ordem alfabética.
  
  n            <- nrow(nomes)  # Conta as formas distintas de AF a analisar.
  id_pessoa    <- integer(n)  # Prepara o identificador do grupo de cada AF.
  status       <- character(n)  # Prepara a descrição da decisão de cada AF.
  candidatos   <- rep(NA_character_, n)  # Prepara o registro dos grupos possíveis nos casos ambíguos.
  rep_nome     <- character(0)  # Guarda o AF que iniciou cada grupo.
  rep_tokens   <- list()  # Guarda as partes da referência fixa de cada grupo.
  grupo_aus    <- list()  # Guarda abreviações já vistas para o desempate, não para escolher o rótulo final.
  grupo_tam    <- integer(0)  # Conta quantos AFs diferentes já entraram em cada grupo.
  indice       <- new.env(hash = TRUE)  # Cria um índice que relaciona palavras a grupos candidatos.
  prox_id      <- 0L  # Inicia a numeração dos grupos.
  
  novo_grupo <- function(i, registrar) {  # Define como criar um grupo para o nome em análise.
    prox_id               <<- prox_id + 1L  # Gera o próximo número de grupo.
    rep_nome[prox_id]     <<- nomes$AF[i]  # Guarda o AF original como referência do novo grupo.
    rep_tokens[[prox_id]] <<- nomes$tokens[[i]]  # Guarda todas as partes da referência, incluindo repetições.
    grupo_aus[[prox_id]]  <<- nomes$aus[[i]]  # Guarda o AU normalizado inicialmente associado à referência.
    grupo_tam[prox_id]    <<- 1L  # Inicia o grupo com uma variação de AF.
    if (registrar) {  # Decide se o grupo pode ser encontrado por outros nomes.
      for (t in unique(nomes$tokens[[i]])) indice[[t]] <- c(indice[[t]], prox_id)  # Registra cada palavra uma vez no índice; não elimina repetições usadas na comparação.
    }  # Encerra o bloco de instruções ou a definição acima.
    prox_id  # Devolve o número do grupo criado.
  }  # Encerra o bloco de instruções ou a definição acima.
  
  for (i in seq_len(n)) {  # Percorre os nomes na ordem definida.
    tk <- nomes$tokens[[i]]  # Recupera as partes do nome atual.
    
    # nome com tokens de menos: não agrupa
    if (length(unique(tk)) < min_tokens) {  # Se há menos de duas partes distintas, não tenta associar a outros grupos.
      id_pessoa[i] <- novo_grupo(i, registrar = FALSE)  # Cria grupo isolado que não recebe outros nomes.
      status[i]    <- "poucos_tokens"  # Sinaliza que o registro tem pouca informação.
      next  # Passa ao próximo nome, encerrando a decisão atual.
    }  # Encerra o bloco de instruções ou a definição acima.
    
    # ---- candidatos (filtro rápido pelo índice, depois confere com encaixa())
    ancoras <- tk[nchar(tk) > 3]  # Seleciona as palavras de quatro ou mais letras para buscar grupos candidatos.
    if (length(ancoras) == 0) ancoras <- tk[nchar(tk) >= 2]  # Sem palavras longas, usa partes de duas ou mais letras na busca inicial.
    
    listas <- lapply(ancoras, function(t) indice[[t]])  # Consulta os grupos que contêm cada palavra na referência.
    cands  <- if (length(ancoras) == 0 || any(vapply(listas, is.null, logical(1)))) {  # Verifica se falta uma palavra necessária ou se não há palavras para buscar.
      integer(0)  # Define que nenhum grupo foi encontrado nessa busca.
    } else {  # Define o que fazer quando a condição anterior não é atendida.
      Reduce(intersect, listas)  # Mantém os grupos que contêm todas as palavras procuradas.
    }  # Encerra o bloco de instruções ou a definição acima.
    cands <- cands[vapply(cands, function(g) encaixa(tk, rep_tokens[[g]]), logical(1))]  # Confere palavras e iniciais em cada referência candidata.
    
    if (length(cands) == 0L) {  # Se nenhum grupo passou nas regras, cria outro.
      id_pessoa[i] <- novo_grupo(i, registrar = TRUE)  # Cria um grupo cuja referência pode receber futuras variações.
      status[i]    <- "representante"  # Marca o nome que abriu o grupo.
      next  # Passa ao próximo nome, encerrando a decisão atual.
    }  # Encerra o bloco de instruções ou a definição acima.
    
    escolhido <- cands[1]  # Prepara o primeiro candidato como escolha inicial.
    status[i] <- "agrupado"  # Marca a associação a um grupo existente.
    
    if (length(cands) > 1L) {  # Identifica que há mais de um grupo compatível.
      candidatos[i] <- paste(rep_nome[cands], collapse = " | ")  # Registra todas as referências possíveis antes do desempate.
      status[i]     <- "agrupado_ambiguo"  # Mantém a sinalização de dúvida mesmo após escolher um grupo.
      
      com_mesmo_au <- cands[vapply(cands, function(g) any(nomes$aus[[i]] %in% grupo_aus[[g]]),  # Busca os candidatos que já contêm o mesmo AU normalizado.
                                   logical(1))]  # Exige uma resposta sim ou não para cada candidato e conclui a seleção.
      if (length(com_mesmo_au) > 0) cands <- com_mesmo_au  # Se houver coincidência de AU, restringe o desempate a esses candidatos.
      escolhido <- cands[order(-grupo_tam[cands], cands)][1]  # Escolhe mais variações de AF; empate: menor ID, ou grupo criado primeiro.
    }  # Encerra o bloco de instruções ou a definição acima.
    
    id_pessoa[i]            <- escolhido  # Registra o grupo escolhido para o nome atual.
    grupo_aus[[escolhido]]  <- union(grupo_aus[[escolhido]], nomes$aus[[i]])  # Acrescenta o AU à lista auxiliar do grupo, sem mudar sua referência.
    grupo_tam[escolhido]    <- grupo_tam[escolhido] + 1L  # Conta mais uma forma distinta de AF no grupo.
  }  # Encerra o bloco de instruções ou a definição acima.
  
  nomes %>%  # Começa a organizar a tabela de decisões do agrupamento.
    mutate(id_pessoa = id_pessoa, status = status, candidatos = candidatos) %>%  # Acrescenta identificadores, decisões e candidatos de cada nome.
    mutate(AF_referencia = rep_nome[id_pessoa]) %>%  # Acrescenta a referência original do grupo, inclusive nos grupos isolados.
    select(AF, id_pessoa, AF_referencia, status, candidatos)  # Devolve o mapa que liga cada AF ao seu grupo e à sua referência.
}  # Encerra o bloco de instruções ou a definição acima.


# 5) AU padronizado: usar diretamente o AU do AF de referência.
# Não há contagem de frequência nem escolha pelo comprimento de AU.
# O AU original da referência é preservado; não é abreviado novamente.
aus_inconsistentes <- tabela_autores %>%  # Verifica a premissa de que cada AF tem somente um AU original.
  group_by(AF) %>%  # Analisa separadamente cada forma original de AF.
  summarise(n_AU = n_distinct(AU), .groups = "drop") %>%  # Conta quantas abreviações diferentes cada AF apresenta.
  filter(n_AU > 1L)  # Mantém apenas violações da premissa; não escolhe um AU arbitrariamente.
if (nrow(aus_inconsistentes) > 0L) {  # Interrompe o processamento se houver AF com AUs diferentes.
  print(aus_inconsistentes)  # Mostra os nomes que precisam ser conferidos.
  stop("Há AFs associados a mais de um AU. Confira esses registros antes de continuar.")  # Para a execução com uma explicação da inconsistência.
}  # Encerra o bloco de instruções ou a definição acima.
mapa_nomes <- agrupar_nomes(tabela_autores)  # Executa o agrupamento com a regra corrigida de iniciais repetidas.
au_por_af <- tabela_autores %>%  # Prepara a correspondência entre AF original e seu AU.
  distinct(AF, AU) %>%  # Mantém uma ocorrência de cada combinação exata de AF e AU.
  rename(AF_referencia = AF, AU_referencia = AU)  # Identifica as colunas que serão usadas para localizar o AU da referência.
au_padrao <- mapa_nomes %>%  # Começa a obter um rótulo para cada grupo.
  distinct(id_pessoa, AF_referencia) %>%  # Mantém uma linha por grupo e referência.
  left_join(au_por_af, by = "AF_referencia") %>%  # Busca o AU original do AF que iniciou o grupo.
  mutate(AU_padrao = AU_referencia)  # Usa diretamente o AU da referência, sem frequência ou nova abreviação.
stopifnot(!anyNA(au_padrao$AU_referencia))  # Confirma que todos os grupos encontraram o AU de sua referência.
# O ID só é acrescentado quando grupos distintos recebem exatamente o mesmo AU.
au_padrao <- au_padrao %>%  # Ajusta apenas rótulos iguais entre grupos diferentes.
  group_by(AU_referencia) %>%  # Reúne grupos com o mesmo AU da referência para detectar rótulos iguais.
  mutate(AU_padrao = if (n_distinct(id_pessoa) > 1L) {  # Verifica se a mesma abreviação foi atribuída a grupos distintos.
    paste0(AU_referencia, " [ID_", id_pessoa, "]")  # Acrescenta o ID ao final da abreviação de cada grupo.
  } else {  # Define o que fazer quando a condição anterior não é atendida.
    AU_referencia  # Mantém o AU original quando ele aparece em apenas um grupo.
  }) %>%  # Conclui esta etapa e passa a tabela para a próxima.
  ungroup()  # Encerra o agrupamento temporário da tabela.
stopifnot(anyDuplicated(au_padrao$id_pessoa) == 0L)  # Confirma que cada ID aparece uma única vez na tabela de rótulos.
stopifnot(anyDuplicated(au_padrao$AU_padrao) == 0L)  # Confirma que os rótulos finais distinguem todos os grupos.

# 6) Tabelas finais e informações de conferência.
tabela_autores_au <- tabela_autores %>%  # Parte dos nomes e abreviações originais para organizar a saída.
  left_join(mapa_nomes, by = "AF") %>%  # Acrescenta grupo, referência, status e candidatos usando o AF original.
  left_join(select(au_padrao, id_pessoa, AU_referencia, AU_padrao), by = "id_pessoa") %>%  # Acrescenta AU da referência e rótulo final sem duplicar AF_referencia.
  group_by(id_pessoa) %>%  # Realiza a contagem separadamente para cada grupo.
  mutate(n_variantes = n_distinct(AF)) %>%  # Conta as formas diferentes de AF reunidas no grupo.
  ungroup() %>%  # Encerra o agrupamento temporário da tabela.
  arrange(id_pessoa, AF)  # Ordena por identificador e depois por nome original.

revisar_ambiguos <- tabela_autores_au %>%  # Cria uma tabela exclusiva para revisar as associações com dúvida.
  filter(status == "agrupado_ambiguo") %>%  # Seleciona os nomes que cabiam em mais de um grupo.
  distinct(AF, AU, id_pessoa, AF_referencia, AU_padrao, candidatos)  # Preserva dados originais, escolha final e referências alternativas.

grupos_unidos <- tabela_autores_au %>%  # Cria a tabela dos grupos que reuniram várias formas de AF.
  filter(n_variantes > 1L) %>%  # Seleciona grupos com pelo menos duas variações de AF.
  select(id_pessoa, AF, AU, AF_referencia, AU_padrao, status)  # Mantém as informações para conferir as junções.

conferencia <- tabela_autores_au %>%  # Cria um resumo de cada grupo formado.
  group_by(id_pessoa, AF_referencia, AU_padronizado = AU_padrao) %>%  # Identifica cada grupo com referência e rótulo final.
  summarise(  # Inicia o resumo das informações de cada grupo.
    n_AF = n_distinct(AF),  # Conta quantos AFs diferentes estão no grupo.
    AFs_agrupados = paste(unique(AF), collapse = " / "),  # Reúne as formas originais de AF em um texto para leitura.
    AUs_originais = paste(unique(AU), collapse = " / "),  # Reúne as abreviações originais em um texto para leitura.
    .groups = "drop"  # Remove o agrupamento da tabela resumida.
  ) %>%  # Conclui esta etapa e passa a tabela para a próxima.
  arrange(desc(n_AF), AU_padronizado)  # Mostra primeiro os grupos com mais variações.

de_para_AU <- tabela_autores_au %>%  # Cria a correspondência de cada AF para o rótulo final.
  distinct(AF, AU_padrao)  # Mantém uma linha por AF e rótulo, sem repetições.

tabela_final <- tabela_autores_au %>%  # Organiza a tabela final para leitura e exportação.
  select(AF, AU, id_pessoa, AF_referencia, AU_referencia, AU_padronizado = AU_padrao, status) %>%  # Mantém originais, ID, referência, AU da referência, rótulo final e decisão.
  arrange(AF)  # Ordena alfabeticamente pelo AF.



#SUBSTITUIR OS NOMES PADRONIZADOS NA REDE, DEIXANDO SÓ UM 

tabela_autores_padronizada <- tabela_final

tabela_autores_padronizada <- tabela_autores_padronizada %>% 
  select(AF, AU_padronizado)

#ler a primeira matriz com todos os nomes
matriz_autores_AF

# Verifica se algum AF está associado a mais de um nome padronizado.
if (anyDuplicated(tabela_autores_padronizada$AF) > 0) {
  stop("Existem nomes AF associados a mais de um AU_padronizado. Revise a tabela.")
}

# Localiza cada autor da matriz na coluna AF da tabela de padronização.
posicoes <- match(rownames(matriz_autores_AF), tabela_autores_padronizada$AF)

# Interrompe caso algum autor da matriz não esteja na tabela.
if (anyNA(posicoes)) {
  stop("Existem autores da matriz que não foram encontrados na coluna AF.")
}

# Recupera os nomes padronizados na mesma ordem das linhas da matriz.
nomes_padronizados <- tabela_autores_padronizada$AU_padronizado[posicoes]

# Verifica se todos os autores possuem um nome padronizado.
if (anyNA(nomes_padronizados) || any(trimws(nomes_padronizados) == "")) {
  stop("Existem autores sem AU_padronizado.")
}

# Confere se linhas e colunas representam os mesmos autores, na mesma ordem.
if (!identical(rownames(matriz_autores_AF), colnames(matriz_autores_AF))) {
  stop("Os nomes das linhas e colunas precisam estar na mesma ordem.")
}

# Soma as linhas que pertencem ao mesmo autor padronizado.
matriz_autores_AU <- rowsum(
  matriz_autores_AF,
  group = nomes_padronizados,
  reorder = FALSE
)

# Soma as colunas que pertencem ao mesmo autor padronizado.
matriz_autores_AU <- t(
  rowsum(
    t(matriz_autores_AU),
    group = nomes_padronizados,
    reorder = FALSE
  )
)


#salva matriz pura, com pesos e loop padronizada
write.table(
  matriz_autores_AU,
  file = "caminho.txt",
  sep = ";",
  quote = FALSE,
  row.names = TRUE,
  col.names = NA
)


#CRIAR IDS PARA OS PESQUISADORES

# Cria a tabela que relaciona cada autor a um ID.
tabela_ids <- data.frame(
  ID = paste0("V", seq_len(nrow(matriz_autores_AU))),
  AU_padronizado = rownames(matriz_autores_AU)
)

matriz_autores_ids <- matriz_autores_AU

# Substitui os nomes das linhas pelos IDs.
rownames(matriz_autores_ids) <- tabela_ids$ID

# Substitui os nomes das colunas pelos mesmos IDs.
colnames(matriz_autores_ids) <- tabela_ids$ID

#salva matriz com os ids, com pesos e loop padronizada

tabela_publicacoes <- data.frame(
  ID = tabela_ids$ID,
  Nome = tabela_ids$AU_padronizado,
  Publicacoes = diag(matriz_autores_ids)
)


# Reúne os nomes AF de cada autor que aparece na matriz original.
nomes_AF <- tabela_final %>%
  dplyr::filter(AF %in% rownames(matriz_autores_AF)) %>%
  dplyr::group_by(AU_padronizado) %>%
  dplyr::summarise(
    AF = paste(sort(unique(AF)), collapse = "; "),
    .groups = "drop"
  )

# Acrescenta os nomes AF à tabela de publicações.
tabela_publicacoes <- tabela_publicacoes %>%
  dplyr::left_join(
    nomes_AF,
    by = c("Nome" = "AU_padronizado")
  ) %>%
  dplyr::select(ID, Nome, AF, Publicacoes)

dim(matriz_autores_AF) #696 x 696
dim(matriz_autores_AU) #552 x 552
dim(matriz_autores_ids) #552 x 552


##############################################################################
# MEDIDAS DE CENTRALIDADE
##############################################################################
# O mesmo procedimento é aplicado às redes de autores, instituições e países.
# Para outra rede, substitua os objetos pelos grafos correspondentes.

# Grau: número de coautores distintos
grau_autores <- degree(
  g_autores_adj,
  mode = "all"
)

# Força: soma das frequências de colaboração
forca_autores <- strength(
  g_autores_pesos,
  mode = "all",
  weights = E(g_autores_pesos)$weight
)

# Proximidade harmônica normalizada para a rede de coautoria, que é desconexa
proximidade_harmonica_autores <- harmonic_centrality(
  g_autores_adj,
  normalized = TRUE,
  weights = NA
)

# Intermediação normalizada
intermediacao_autores <- betweenness(
  g_autores_adj,
  directed = FALSE,
  normalized = TRUE,
  weights = NA
)

# Centralidade de autovetor
autovetor_autores <- eigen_centrality(
  g_autores_adj,
  directed = FALSE,
  weights = NA
)$vector

# Reunir as medidas na ordem dos vértices
ordem_autores <- V(g_autores_adj)$name

tabela_centralidades_autores <- data.frame(
  Autor = ordem_autores,
  Grau = as.numeric(grau_autores[ordem_autores]),
  Forca = as.numeric(forca_autores[ordem_autores]),
  Proximidade_harmonica = as.numeric(
    proximidade_harmonica_autores[ordem_autores]
  ),
  Intermediacao = as.numeric(intermediacao_autores[ordem_autores]),
  Autovetor = as.numeric(autovetor_autores[ordem_autores])
) %>%
  arrange(desc(Grau))

print(tabela_centralidades_autores)




##############################################################################
#DETECÇÂO DE COMUNIDADES
##############################################################################
library(igraph)
library(randnet)

# Configuração da rede de instituições
grafo <- g_instituicoes
matriz <- matriz_adjacencia_univ
layout_rede <- layout_instituicoes
k <- 5
cores <- c("#4E79A7", "#B07AA1", "#E15759", "#76B7B2", "#59A14F")

# Para usar na rede de autores, substitua as cinco linhas acima por:
# grafo <- g_autores_pesos
# matriz <- matriz_adjacencia
# layout_rede <- layout_fr
# k <- 8
# cores <- cores_autores

# Estimar o número de comunidades pelo BHMC e conferir os valores da matriz
BHMC.estimate(matriz)
sort(unique(as.vector(as.matrix(matriz))))

# Colocar a matriz na mesma ordem dos vértices do grafo
nomes_vertices <- V(grafo)$name
A <- matriz[nomes_vertices, nomes_vertices, drop = FALSE]

# Detectar as comunidades com o k escolhido
set.seed(78)
comunidade_ssp <- randnet::reg.SSP(
  A, K = k, tau = 0, lap = TRUE
)$cluster

# Mostrar apenas os rótulos da USP e da UFSCar na rede de instituições.
# Na rede de autores, os rótulos ficam vazios.
rotulos <- rep("", length(nomes_vertices))
rotulos[nomes_vertices == "UNIVERSIDADE DE SÃO PAULO"] <- "USP"
rotulos[nomes_vertices == "FEDERAL UNIVERSITY OF SÃO CARLOS"] <- "UFSCar"

par(mar = c(0, 0, 0, 0))
# Reutilizar o layout da rede para mostrar o espectral esférico
plot(
  grafo,
  layout = layout_rede,
  vertex.size = 5,
  vertex.color = cores[comunidade_ssp],
  vertex.frame.color = NA,
  vertex.label = rotulos,
  vertex.label.cex = 0.8,
  vertex.label.color = "black",
  vertex.label.dist = 1,
  edge.width = 0.5,
  edge.color = grDevices::adjustcolor("gray50", alpha.f = 0.35),
  main = ""
)

legend(
  "right",
  title = "Comunidades",
  legend = seq_len(k),
  fill = cores,
  border = NA,
  bty = "n",
  cex = 0.8
)

table(comunidade_ssp)

# Comparar os três métodos de detecção de comunidades
# 1. Espectral tradicional
set.seed(78)
comunidade_sp <- randnet::reg.SP(
  A, K = k, tau = 0, lap = FALSE
)$cluster

# 2. Espectral com laplaciano normalizado
set.seed(78)
comunidade_lap <- randnet::reg.SP(
  A, K = k, tau = 0, lap = TRUE
)$cluster

# 3. Usar o espectral esférico já calculado como referência de cores
comunidade_ref <- comunidade_ssp

# Alinhar a numeração das comunidades à partição de referência
alinhar <- function(est, referencia) {
  sobreposicao <- table(
    factor(est, levels = seq_len(k)),
    factor(referencia, levels = seq_len(k))
  )
  
  perm <- clue::solve_LSAP(sobreposicao, maximum = TRUE)
  as.integer(perm)[est]
}

particoes <- list(
  "Espectral tradicional" = alinhar(comunidade_sp, comunidade_ref),
  "Laplaciano normalizado" = alinhar(comunidade_lap, comunidade_ref),
  "Espectral esférico" = comunidade_ref
)

# Desenhar os três gráficos lado a lado com o mesmo layout
par_anterior <- par(mfrow = c(1, 3), mar = c(3, 0, 3, 0))

for (metodo in names(particoes)) {
  plot(
    grafo,
    layout = layout_rede,
    vertex.size = 5,
    vertex.color = cores[particoes[[metodo]]],
    vertex.frame.color = NA,
    vertex.label = rotulos,
    vertex.label.cex = 0.8,
    vertex.label.color = "black",
    vertex.label.dist = 1,
    edge.width = 0.5,
    edge.color = grDevices::adjustcolor("gray50", alpha.f = 0.35),
    main = metodo
  )
  
  legend(
    "bottom",
    legend = seq_len(k),
    fill = cores,
    horiz = TRUE,
    border = NA,
    bty = "n",
    cex = 0.8,
    inset = c(0, -0.12),
    xpd = NA
  )
}
par(par_anterior)

# Quantos vértices ficaram em cada grupo
lapply(particoes, table)