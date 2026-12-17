### RSL - INVESTIMENTOS CHINESES NA AMÉRICA LATINA


library(tidyverse)

# 1. Carregamento da base de dados
df <- read_csv("Revisão de Literatura - Planilha Final.csv")


# ==============================================================================
# CONFIGURAÇÃO DO TEMA
# ==============================================================================

# Criando um tema personalizado para remover o aspecto de "trambolho"
tema <- function() {
  theme_minimal() +
    theme(
      # Títulos e textos com cores suaves e não agressivas
      text = element_text(color = "#333333"),
      plot.title = element_text(face = "bold", size = 13, margin = margin(b = 15)),
      axis.title.x = element_text(size = 10, color = "#555555", margin = margin(t = 10)),
      axis.title.y = element_text(size = 10, color = "#555555", margin = margin(r = 10)),
      axis.text = element_text(size = 9, color = "#666666"),
      # Limpando as linhas de fundo para dar leveza
      panel.grid.major = element_line(color = "#E5E5E5", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      # Adicionando um respiro nas margens do gráfico
      plot.margin = margin(20, 20, 20, 20)
    )
}

# ==============================================================================
# 1. EVOLUÇÃO TEMPORAL (Em Linha, Fina e Elegante)
# ==============================================================================
grafico_anos <- df %>%
  count(Ano) %>%
  drop_na(Ano) %>%
  # O group = 1 é essencial para conectar todos os pontos na linha
  ggplot(aes(x = as.factor(Ano), y = n, group = 1)) +
  # Linha fina e elegante
  geom_line(color = cor_base, linewidth = 0.7) +
  # Pontos discretos marcando cada ano
  geom_point(color = cor_base, size = 1.8) +
  tema() +
  labs(title = "Evolução Temporal das Publicações",
       x = "Ano de Publicação",
       y = "Número de Artigos") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(grafico_anos)

# ==============================================================================
# 2. GEOGRAFIA (RELAÇÃO ESTUDADA)
# ==============================================================================
grafico_geografia <- df %>%
  count(`Fluxo Geográfico (Origem → Destino)`) %>%
  drop_na() %>%
  ggplot(aes(x = reorder(`Fluxo Geográfico (Origem → Destino)`, n), y = n)) +
  geom_col(fill = "#2C3E50") +
  coord_flip() +
  theme_minimal() +
  labs(title = "Relação Geográfica Sendo Estudada",
       x = "Fluxo Geográfico (Origem → Destino)",
       y = "Número de Artigos")

print(grafico_geografia)

# ==============================================================================
# 3. MAPEAMENTO DE FONTES PRIMÁRIAS
# ==============================================================================
grafico_bases <- df %>%
  select(`Base de dados (IED)`) %>%
  drop_na() %>%
  # Quebra as strings separadas por vírgula em múltiplas linhas
  separate_rows(`Base de dados (IED)`, sep = ",\\s*") %>%
  # Limpa espaços em branco extras
  mutate(`Base de dados (IED)` = str_trim(`Base de dados (IED)`)) %>%
  count(`Base de dados (IED)`, sort = TRUE) %>%
  # Remove dados faltantes ou vazios
  filter(!`Base de dados (IED)` %in% c("N/A", "", "N/d")) %>%
  # Mantém os top 15 para o gráfico não ficar gigante
  top_n(15, n) %>% 
  ggplot(aes(x = reorder(`Base de dados (IED)`, n), y = n)) +
  geom_col(fill = "#2C3E50") +
  coord_flip() +
  theme_minimal() +
  labs(title = "Fontes Primárias / Bases de Dados Mais Utilizadas",
       x = "Base de Dados",
       y = "Frequência de Uso")

print(grafico_bases)

# ==============================================================================
# 4. TABELA - ARES TEMÁTICAS DOS PERIODICOS
# ==============================================================================
library(ggplot2)

# 1. Dados fechados (n = 39 artigos; 28 veículos distintos)
dados_areas <- data.frame(
  area = c(
    "Economia e Negócios Internacionais\n(17 veículos)",
    "Ciência Política, RI e Direito\n(7 veículos)",
    "Geografia, Energia e Estudos Regionais\n(3 veículos)",
    "Ciências Sociais Gerais / Multidisciplinar\n(1 veículo)"
  ),
  artigos = c(20, 14, 3, 2)
)

# 2. Cálculo automático de percentual e rótulo
dados_areas$pct <- (dados_areas$artigos / sum(dados_areas$artigos)) * 100
dados_areas$rotulo <- sprintf("%d (%.1f%%)", dados_areas$artigos, dados_areas$pct)

# Ordena de cima para baixo (maior no topo)
dados_areas$area <- factor(dados_areas$area, levels = rev(dados_areas$area))

# 3. Gráfico em escala de cinza (clean / ABNT)
grafico_areas <- ggplot(dados_areas, aes(x = artigos, y = area, fill = artigos)) +
  geom_col(width = 0.58, color = "black", linewidth = 0.4) +
  geom_text(
    aes(label = rotulo),
    hjust = -0.15,
    size = 3.8,
    color = "black"
  ) +
  scale_fill_gradient(low = "#D9D9D9", high = "#333333", guide = "none") +
  scale_x_continuous(
    limits = c(0, 24.5),
    breaks = seq(0, 20, by = 5),
    expand = c(0, 0)
  ) +
  labs(
    x = "Número de artigos (n = 39)",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "#E5E5E5", linewidth = 0.4),
    axis.line.x = element_line(color = "black", linewidth = 0.4),
    axis.line.y = element_line(color = "black", linewidth = 0.4),
    axis.text.y = element_text(color = "black", size = 10.5, lineheight = 1.15),
    axis.text.x = element_text(color = "black", size = 10),
    axis.title.x = element_text(color = "black", size = 10.5, margin = margin(t = 10)),
    plot.margin = margin(t = 10, r = 20, b = 10, l = 10)
  )

# Exibe na tela
print(grafico_areas)

# 4. Exporta em alta resolução (300 dpi) para inserir no Word/Docs/LaTeX
ggsave(
  filename = "grafico_areas_periodicos.png",
  plot = grafico_areas,
  width = 8,
  height = 3.8,
  dpi = 300,
  bg = "white"
)

# ==============================================================================
# 5. FIGURA - FLUXOGRAMA DOS ARTIGOS
# ==============================================================================

library(DiagrammeR)

# Geração do Fluxograma PRISMA 2020 com os dados exatos da revisão
grViz("digraph prisma {
  
  # Configurações globais de design para garantir o aspeto académico
  graph [layout = dot, rankdir = TB]
  node [shape = box, style = rounded, color = black, fontname = Helvetica, fontsize = 11, margin = 0.2]
  edge [color = black, arrowhead = vee, arrowsize = 0.8]

  # Definição dos nós (as caixas do teu fluxograma)
  id_db [label = 'Registos identificados nas bases de dados\\n(n = 431)\\n\\nWeb of Science: 221\\nScopus: 198\\nSciELO: 12']
  id_dupes [label = 'Registos removidos antes da triagem:\\nRegistos duplicados (n = 159)']
  
  screen [label = 'Registos triados\\n(n = 272)']
  screen_ex [label = 'Registos excluídos\\n(n = 214)']
  
  sought [label = 'Relatórios procurados para recuperação\\n(n = 58)']
  not_retrieved [label = 'Relatórios não recuperados\\n(n = 0)']
  
  assessed [label = 'Relatórios avaliados na íntegra\\n(n = 58)']
  excluded [label = 'Relatórios excluídos (n = 19):\\n\\nContexto regional alheio à AL (n = 10)\\nFoco em gestão corporativa (n = 6)\\nFoco em capital invertido na China (n = 2)\\nAusência de análise político-econômica (n = 1)']
  
  included [label = 'Estudos incluídos na revisão\\n(n = 39)']

  # Definição dos alinhamentos horizontais para as caixas laterais
  {rank = same; id_db; id_dupes}
  {rank = same; screen; screen_ex}
  {rank = same; sought; not_retrieved}
  {rank = same; assessed; excluded}

  # Definição das conexões verticais e horizontais (as setas)
  id_db -> id_dupes [minlen=2]
  id_db -> screen
  
  screen -> screen_ex [minlen=2]
  screen -> sought
  
  sought -> not_retrieved [minlen=2]
  sought -> assessed
  
  assessed -> excluded [minlen=2]
  assessed -> included
}")