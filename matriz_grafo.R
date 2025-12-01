if(!require(igraph)) install.packages("igraph")
if(!require(visNetwork)) install.packages("visNetwork")
library(igraph)
library(visNetwork)

# 1. DADOS DO QUESTIONÁRIO
dados_brutos <- c(
  # Cristovão C
  1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0,
  # Vinicius G
  1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0,
  # Arthur
  1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
  # João Victor
  1, 1, 0, 1, 1, 0, 0, 0, 0, 0, 1,
  # Daniel
  1, 0, 0, 1, 1, 0, 0, 0, 1, 0, 0,
  # Rodrigo
  1, 1, 0, 0, 0, 0, 1, 0, 0, 1, 0,
  # André
  1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0,
  # Jênie
  1, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0,
  # Zé Vitor
  1, 1, 1, 0, 0, 0, 1, 1, 0, 1, 0,
  # Matheus
  1, 1, 0, 0, 0, 0, 0, 0, 1, 0, 0,
  # Dorce
  1, 1, 1, 0, 1, 0, 1, 1, 0, 1, 1,
  # Felipe Garcia
  0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
  # Estevão A
  0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0,
  # Thiago Aoki
  0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0,
  # Jhuan
  0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0,
  # Gustavo H
  0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0,
  # Joaquim
  0, 0, 1, 1, 0, 0, 0, 0, 0, 0, 0,
  # Rayssa
  0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0,
  # Maisa
  0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0
)

matriz_incidencia <- matrix(
  data = dados_brutos, 
  nrow = 19, ncol = 11, byrow = TRUE,
  dimnames = list(
    c("Cristovão", "Vinicius", "Arthur", "João V", "Daniel", "Rodrigo", "André", 
      "Jênie", "Zé Vitor", "Matheus", "Dorce", "Felipe G", "Estevão", "Thiago", 
      "Jhuan", "Gustavo", "Joaquim", "Rayssa", "Maisa"),
    c("Ação", "RPG", "Indie", "Simul", "Corrida", "Estrat", "Hack", 
      "Luta", "Esportes", "Shoot", "Terror")
  )
)

# 2. CALCULO DAS MATRIZES
matriz_transposta <- t(matriz_incidencia)

matriz_coocorrencia <- matriz_transposta %*% matriz_incidencia
diag(matriz_coocorrencia) <- 0

matriz_similaridade <- matriz_incidencia %*% matriz_transposta
diag(matriz_similaridade) <- 0

# As matrizes
print("---MATRIZ DE INCIDÊNCIA")
print(matriz_incidencia)

print("--- MATRIZ DE coocorrencia")
print(matriz_coocorrencia)

print("--- MATRIZ DE SIMILARIDADE COMPLETA")
print(matriz_similaridade)

# 3. GRAFOS 
# --- GRAFO 1: INCIDÊNCIA
grafo_inc <- graph_from_incidence_matrix(matriz_incidencia)
vis_inc_data <- toVisNetworkData(grafo_inc)
nodes_inc <- vis_inc_data$nodes
links_inc <- vis_inc_data$edges

# Estilização
nodes_inc$color.background <- ifelse(nodes_inc$type == FALSE, "#97C2FC", "#FFD700")
nodes_inc$shape <- ifelse(nodes_inc$type == FALSE, "dot", "box") 
nodes_inc$font.size <- ifelse(nodes_inc$type == FALSE, 14, 20)

# Plotando Incidência
visNetwork(nodes_inc, links_inc, main = "Grafo de Incidência (Alunos x Jogos)") %>% 
  visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  visEdges(arrows = "to") %>% 
  visIgraphLayout(layout = "layout_with_fr")


# --- GRAFO 2: COOCORRÊNCIA
grafo_co <- graph_from_adjacency_matrix(matriz_coocorrencia, mode = "undirected", weighted = TRUE)
vis_co_data <- toVisNetworkData(grafo_co)
nodes_co <- vis_co_data$nodes
links_co <- vis_co_data$edges
colnames(links_co)[3] <- 'width' 

# Plotando Coocorrência
visNetwork(nodes_co, links_co, main = "Rede de Gêneros (Quais jogos andam juntos?)") %>% 
  visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  visIgraphLayout(layout = "layout_with_fr") %>%
  visNodes(color = list(background = "orange", border = "darkred"))


# --- GRAFO 3: SIMILARIDADE
grafo_sim <- graph_from_adjacency_matrix(matriz_similaridade, mode = "undirected", weighted = TRUE)
vis_sim_data <- toVisNetworkData(grafo_sim)
nodes_sim <- vis_sim_data$nodes
links_sim <- vis_sim_data$edges
colnames(links_sim)[3] <- 'width'

# Plotando Similaridade
visNetwork(nodes_sim, links_sim, main = "Rede de Similaridade (Alunos parecidos)") %>% 
  visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  visIgraphLayout(layout = "layout_with_kk") %>% 
  visNodes(color = list(background = "lightgreen", border = "green"))


# --- 4. MÉTRICAS
# Função para não repetir código
metricas_topologicas<- function(grafo, nome_grafo) {
  print(paste("### ANÁLISE DO:", nome_grafo, "###"))
  
  # 1. Grau de Conectividade Média
  print("-> Grau de Conectividade Média:")
  print(mean(degree(grafo)))
  
  # 2. Densidade do Grafo
  print("-> Densidade:")
  print(edge_density(grafo))
  
  # 3. Força de Conectividade Média
  print("-> Força de Conectividade Média:")
  print(mean(strength(grafo)))
  
  # 4. Comprimento Médio do Menor Caminho
  print("-> Comprimento Médio do Menor Caminho:")
  print(mean_distance(grafo, directed = FALSE))
  
}

# --- CALCULANDO PARA OS TRÊS GRAFOS

print(" ")
metricas_topologicas(grafo_inc, "GRAFO DE INCIDÊNCIA")

print(" ")
metricas_topologicas(grafo_co, "GRAFO DE COOCORRÊNCIA")

print(" ")
metricas_topologicas(grafo_sim, "GRAFO DE SIMILARIDADE")