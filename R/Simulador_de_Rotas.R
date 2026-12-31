
# ============================================================
# ROUTELAB - OTIMIZADOR DE ROTAS ESCOLARES
# Demonstração com dados inteiramente fictícios
#
# Comparação:
#   ANTES  = sequência inicial de cadastro
#   DEPOIS = Vizinho Mais Próximo + 2-opt
#
# IMPORTANTE:
# Distâncias calculadas por Haversine (linha reta entre pontos).
# Não representam trajetos reais pelas ruas.
# ============================================================

library(shiny)
library(bslib)
library(leaflet)
library(dplyr)
library(tidyr)
library(DT)
library(ggplot2)
library(scales)

# ============================================================
# 1. CONFIGURAÇÕES
# ============================================================

ESCOLA <- data.frame(
  id = "ESCOLA",
  nome = "Escola Municipal - Exemplo",
  lat = -21.1378,
  lon = -47.9903
)

# ============================================================
# 2. FUNÇÕES GEOGRÁFICAS
# ============================================================

haversine_km <- function(lat1, lon1, lat2, lon2) {
  
  raio <- 6371
  
  lat1 <- lat1 * pi / 180
  lon1 <- lon1 * pi / 180
  lat2 <- lat2 * pi / 180
  lon2 <- lon2 * pi / 180
  
  dlat <- lat2 - lat1
  dlon <- lon2 - lon1
  
  a <- sin(dlat / 2)^2 +
    cos(lat1) * cos(lat2) * sin(dlon / 2)^2
  
  2 * raio * atan2(sqrt(a), sqrt(1 - a))
}


distancia_rota <- function(df, escola = ESCOLA) {
  
  if (nrow(df) == 0) return(0)
  
  lat <- c(escola$lat, df$lat, escola$lat)
  lon <- c(escola$lon, df$lon, escola$lon)
  
  sum(
    haversine_km(
      lat[-length(lat)],
      lon[-length(lon)],
      lat[-1],
      lon[-1]
    )
  )
}


# ============================================================
# 3. OTIMIZAÇÃO DE ORDEM
#    VIZINHO MAIS PRÓXIMO + 2-OPT
# ============================================================

otimizar_ordem <- function(df, escola = ESCOLA) {
  
  n <- nrow(df)
  
  if (n <= 2) {
    return(df %>% mutate(ordem_otimizada = row_number()))
  }
  
  # Matriz de distâncias
  coordenadas <- rbind(
    data.frame(lat = escola$lat, lon = escola$lon),
    df %>% select(lat, lon)
  )
  
  matriz <- as.matrix(
    dist(
      coordenadas,
      method = "euclidean"
    )
  )
  
  # A matriz euclidiana é usada apenas para gerar a ordem inicial.
  # A avaliação final da rota utiliza Haversine.
  
  # Vizinho mais próximo
  nao_visitados <- seq_len(n)
  ordem <- integer(0)
  
  atual <- 1
  
  while (length(nao_visitados) > 0) {
    
    distancias <- matriz[atual, nao_visitados + 1]
    
    proximo <- nao_visitados[which.min(distancias)]
    
    ordem <- c(ordem, proximo)
    
    nao_visitados <- setdiff(nao_visitados, proximo)
    
    atual <- proximo + 1
  }
  
  # Função para avaliar a rota
  calcular <- function(ordem_atual) {
    distancia_rota(df[ordem_atual, ], escola)
  }
  
  # 2-opt
  melhorou <- TRUE
  iteracoes <- 0
  
  while (melhorou && iteracoes < 100) {
    
    melhorou <- FALSE
    iteracoes <- iteracoes + 1
    
    distancia_atual <- calcular(ordem)
    
    for (i in 1:(n - 1)) {
      
      for (j in (i + 1):n) {
        
        nova_ordem <- ordem
        
        nova_ordem[i:j] <- rev(nova_ordem[i:j])
        
        nova_distancia <- calcular(nova_ordem)
        
        if (nova_distancia + 1e-8 < distancia_atual) {
          
          ordem <- nova_ordem
          
          distancia_atual <- nova_distancia
          
          melhorou <- TRUE
        }
      }
    }
  }
  
  df[ordem, ] %>%
    mutate(ordem_otimizada = row_number())
}


# ============================================================
# 4. GERAÇÃO DOS DADOS FICTÍCIOS
# ============================================================

gerar_cenario <- function(
    n_alunos,
    n_onibus,
    capacidade,
    seed
) {
  
  set.seed(seed)
  
  escola <- ESCOLA
  
  # Centros fictícios de bairros
  centros <- data.frame(
    bairro = seq_len(max(4, n_onibus)),
    lat = escola$lat + rnorm(max(4, n_onibus), 0, 0.018),
    lon = escola$lon + rnorm(max(4, n_onibus), 0, 0.018)
  )
  
  alunos <- data.frame(
    id = sprintf("AL-%03d", seq_len(n_alunos)),
    bairro = sample(
      centros$bairro,
      n_alunos,
      replace = TRUE
    )
  ) %>%
    left_join(centros, by = "bairro") %>%
    mutate(
      lat = lat + rnorm(n(), 0, 0.004),
      lon = lon + rnorm(n(), 0, 0.004)
    ) %>%
    select(id, bairro, lat, lon)
  
  # Agrupamento espacial inicial
  km <- kmeans(
    alunos %>% select(lat, lon),
    centers = n_onibus,
    nstart = 20
  )
  
  alunos$cluster <- km$cluster
  
  # Verificação da capacidade total
  capacidade_total <- n_onibus * capacidade
  
  if (n_alunos > capacidade_total) {
    stop(
      paste0(
        "A demanda de ", n_alunos,
        " alunos supera a capacidade total de ",
        capacidade_total, " vagas."
      )
    )
  }
  
  # Alocação capacitada:
  # cada aluno é direcionado ao centro mais próximo
  # que ainda possui vagas.
  centros_km <- as.data.frame(km$centers)
  
  vagas <- rep(capacidade, n_onibus)
  
  alocacao <- integer(n_alunos)
  
  dist_minima <- apply(
    sapply(seq_len(n_onibus), function(i) {
      haversine_km(
        alunos$lat,
        alunos$lon,
        centros_km$lat[i],
        centros_km$lon[i]
      )
    }),
    1,
    min
  )
  
  ordem_alocacao <- order(dist_minima)
  
  for (idx in ordem_alocacao) {
    
    distancias <- sapply(seq_len(n_onibus), function(i) {
      haversine_km(
        alunos$lat[idx],
        alunos$lon[idx],
        centros_km$lat[i],
        centros_km$lon[i]
      )
    })
    
    candidatos <- order(distancias)
    
    candidatos <- candidatos[vagas[candidatos] > 0]
    
    escolhido <- candidatos[1]
    
    alocacao[idx] <- escolhido
    
    vagas[escolhido] <- vagas[escolhido] - 1
  }
  
  alunos$rota <- paste0("Ônibus ", alocacao)
  
  # Ordem original: sequência de cadastro dos alunos
  alunos <- alunos %>%
    arrange(id) %>%
    group_by(rota) %>%
    mutate(ordem_original = row_number()) %>%
    ungroup()
  
  # Otimização independente para cada ônibus
  rotas_otimizadas <- bind_rows(
    lapply(unique(alunos$rota), function(r) {
      
      df <- alunos %>%
        filter(rota == r) %>%
        arrange(ordem_original)
      
      otimizar_ordem(df) %>%
        mutate(rota = r)
    })
  )
  
  # Distâncias antes e depois
  resumo <- bind_rows(
    lapply(unique(alunos$rota), function(r) {
      
      df <- alunos %>% filter(rota == r)
      
      df_otim <- rotas_otimizadas %>% filter(rota == r)
      
      distancia_antes <- distancia_rota(
        df %>% arrange(ordem_original)
      )
      
      distancia_depois <- distancia_rota(
        df_otim %>% arrange(ordem_otimizada)
      )
      
      data.frame(
        rota = r,
        alunos = nrow(df),
        capacidade = capacidade,
        ocupacao_pct = nrow(df) / capacidade * 100,
        antes_km = distancia_antes,
        depois_km = distancia_depois,
        economia_km = distancia_antes - distancia_depois,
        economia_pct = ifelse(
          distancia_antes > 0,
          (distancia_antes - distancia_depois) /
            distancia_antes * 100,
          0
        )
      )
    })
  )
  
  list(
    escola = escola,
    alunos = alunos,
    rotas = rotas_otimizadas,
    resumo = resumo
  )
}


# ============================================================
# 5. TEMA VISUAL
# ============================================================

tema <- bs_theme(
  version = 5,
  bootswatch = "zephyr",
  primary = "#2563eb",
  secondary = "#64748b",
  success = "#16a34a",
  base_font = font_google("Inter")
)


# ============================================================
# 6. INTERFACE
# ============================================================

ui <- page_navbar(
  
  title = "RouteLab | Inteligência Logística",
  
  theme = tema,
  
  header = tags$div(
    style = paste(
      "padding: 8px 20px;",
      "background: #eff6ff;",
      "color: #1e40af;",
      "font-size: 12px;",
      "font-weight: 600;"
    ),
    "SIMULAÇÃO DEMONSTRATIVA — TODOS OS DADOS SÃO FICTÍCIOS"
  ),
  
  sidebar = sidebar(
    
    width = 290,
    
    h5("Configuração do cenário"),
    
    sliderInput(
      "n_alunos",
      "Quantidade de alunos",
      min = 20,
      max = 120,
      value = 54,
      step = 2
    ),
    
    sliderInput(
      "n_onibus",
      "Quantidade de ônibus",
      min = 2,
      max = 8,
      value = 4
    ),
    
    sliderInput(
      "capacidade",
      "Capacidade por ônibus",
      min = 10,
      max = 45,
      value = 18
    ),
    
    numericInput(
      "seed",
      "Semente do cenário",
      value = 42,
      min = 1,
      max = 99999
    ),
    
    hr(),
    
    h5("Parâmetros econômicos"),
    
    numericInput(
      "custo_km",
      "Custo operacional estimado (R$/km)",
      value = 4.50,
      min = 0,
      step = 0.10
    ),
    
    numericInput(
      "dias_mes",
      "Dias de operação por mês",
      value = 22,
      min = 1,
      max = 31
    ),
    
    selectInput(
      "filtro_rota",
      "Ônibus em destaque",
      choices = c("Todos", paste("Ônibus", 1:8)),
      selected = "Todos"
    ),
    
    actionButton(
      "otimizar",
      "Gerar e otimizar cenário",
      class = "btn-primary w-100"
    ),
    
    hr(),
    
    p(
      "A simulação mantém os alunos de cada ônibus e reorganiza apenas a sequência das paradas.",
      style = "font-size: 12px; color: #64748b;"
    )
  ),
  
  # ==========================================================
  # ABA 1 - MAPA & ROTAS
  # ==========================================================
  
  nav_panel(
    
    "Mapa & Rotas",
    
    layout_column_wrap(
      width = 1/4,
      value_box(
        title = "Distância inicial",
        value = textOutput("kpi_antes", inline = TRUE),
        showcase = bsicons::bs_icon("map")
      ),
      value_box(
        title = "Distância otimizada",
        value = textOutput("kpi_depois", inline = TRUE),
        showcase = bsicons::bs_icon("signpost-split"),
        theme = "primary"
      ),
      value_box(
        title = "Economia estimada",
        value = textOutput("kpi_economia", inline = TRUE),
        showcase = bsicons::bs_icon("graph-down-arrow"),
        theme = "success"
      ),
      value_box(
        title = "Redução percentual",
        value = textOutput("kpi_percentual", inline = TRUE),
        showcase = bsicons::bs_icon("percent"),
        theme = "success"
      )
    ),
    
    layout_columns(
      
      col_widths = c(6, 6),
      
      card(
        card_header(
          div(
            span("01 | ANTES", style = "font-weight: 700;"),
            span(
              " Sequência inicial de cadastro",
              style = "color: #64748b; font-size: 12px;"
            )
          )
        ),
        leafletOutput("mapa_antes", height = "480px")
      ),
      
      card(
        card_header(
          div(
            span("02 | DEPOIS", style = "font-weight: 700; color: #2563eb;"),
            span(
              " Sequência otimizada",
              style = "color: #64748b; font-size: 12px;"
            )
          )
        ),
        leafletOutput("mapa_depois", height = "480px")
      )
    ),
    
    card(
      card_header("Como interpretar a comparação"),
      p(
        "Os dois mapas utilizam os mesmos alunos e a mesma alocação por ônibus. ",
        "A diferença visual representa a reorganização da sequência de visitas."
      ),
      p(
        "As linhas são ligações geográficas estimadas entre os pontos. ",
        "Não são trajetos viários."
      )
    )
  ),
  
  # ==========================================================
  # ABA 2 - COMPARATIVO DA FROTA
  # ==========================================================
  
  nav_panel(
    
    "Comparativo da Frota",
    
    layout_column_wrap(
      width = 1/2,
      
      card(
        card_header("Distância por ônibus: antes x depois"),
        plotOutput("grafico_distancia", height = "330px")
      ),
      
      card(
        card_header("Ocupação da frota"),
        plotOutput("grafico_ocupacao", height = "330px")
      )
    ),
    
    card(
      card_header("Resultado econômico da simulação"),
      tableOutput("tabela_economia")
    ),
    
    card(
      card_header("Premissas do cálculo"),
      p(
        "A economia mensal é calculada multiplicando a redução diária estimada ",
        "pelo custo informado por quilômetro e pelos dias de operação no mês."
      ),
      p(
        strong("Fórmula: "),
        "economia diária (km) × custo por km × dias de operação."
      ),
      p(
        "O resultado é uma estimativa didática. Não contempla diferenças de ",
        "tempo de viagem, trânsito, relevo, manutenção ou custos fixos."
      )
    )
  ),
  
  # ==========================================================
  # ABA 3 - ORDEM DE EMBARQUE
  # ==========================================================
  
  nav_panel(
    
    "Ordem de Embarque",
    
    card(
      card_header("Comparação da sequência de paradas"),
      DTOutput("tabela_paradas")
    ),
    
    downloadButton(
      "download_csv",
      "Exportar comparação CSV",
      class = "btn-primary"
    )
  )
)


# ============================================================
# 7. SERVER
# ============================================================

server <- function(input, output, session) {
  
  # Cenário inicial
  resultado <- eventReactive(
    input$otimizar,
    {
      req(input$n_alunos, input$n_onibus, input$capacidade)
      
      tryCatch(
        gerar_cenario(
          n_alunos = input$n_alunos,
          n_onibus = input$n_onibus,
          capacidade = input$capacidade,
          seed = input$seed
        ),
        error = function(e) {
          showNotification(
            conditionMessage(e),
            type = "error",
            duration = 8
          )
          NULL
        }
      )
    },
    ignoreNULL = FALSE
  )
  
  # Dados válidos
  dados <- reactive({
    req(resultado())
    resultado()
  })
  
  # Filtro de ônibus
  rotas_filtradas <- reactive({
    
    df <- dados()$rotas
    
    if (
      !is.null(input$filtro_rota) &&
      input$filtro_rota != "Todos"
    ) {
      df <- df %>% filter(rota == input$filtro_rota)
    }
    
    df
  })
  
  # Resumo filtrado
  resumo_filtrado <- reactive({
    
    df <- dados()$resumo
    
    if (
      !is.null(input$filtro_rota) &&
      input$filtro_rota != "Todos"
    ) {
      df <- df %>% filter(rota == input$filtro_rota)
    }
    
    df
  })
  
  # Atualiza opções de filtro
  observeEvent(resultado(), {
    
    req(resultado())
    
    updateSelectInput(
      session,
      "filtro_rota",
      choices = c("Todos", unique(resultado()$resumo$rota)),
      selected = "Todos"
    )
  })
  
  # ==========================================================
  # KPIs
  # ==========================================================
  
  output$kpi_antes <- renderText({
    paste0(
      number(
        sum(resumo_filtrado()$antes_km),
        accuracy = 0.1,
        decimal.mark = ","
      ),
      " km"
    )
  })
  
  output$kpi_depois <- renderText({
    paste0(
      number(
        sum(resumo_filtrado()$depois_km),
        accuracy = 0.1,
        decimal.mark = ","
      ),
      " km"
    )
  })
  
  output$kpi_economia <- renderText({
    paste0(
      number(
        sum(resumo_filtrado()$economia_km),
        accuracy = 0.1,
        decimal.mark = ","
      ),
      " km"
    )
  })
  
  output$kpi_percentual <- renderText({
    
    df <- resumo_filtrado()
    
    antes <- sum(df$antes_km)
    depois <- sum(df$depois_km)
    
    pct <- if (antes > 0) {
      (antes - depois) / antes * 100
    } else {
      0
    }
    
    paste0(
      number(pct, accuracy = 0.1, decimal.mark = ","),
      "%"
    )
  })
  
  # ==========================================================
  # FUNÇÃO PARA CONSTRUIR OS MAPAS
  # ==========================================================
  
  construir_mapa <- function(tipo = c("antes", "depois")) {
    
    tipo <- match.arg(tipo)
    
    res <- dados()
    
    df <- rotas_filtradas()
    
    escola <- res$escola
    
    rotas <- unique(df$rota)
    
    pal <- colorFactor(
      palette = "Set1",
      domain = unique(res$rotas$rota)
    )
    
    m <- leaflet() %>%
      addProviderTiles(
        providers$CartoDB.Positron
      ) %>%
      addMarkers(
        lng = escola$lon,
        lat = escola$lat,
        popup = "<b>ESCOLA</b><br>Origem e destino",
        label = "Escola"
      )
    
    for (r in rotas) {
      
      pontos <- df %>%
        filter(rota == r)
      
      if (tipo == "antes") {
        
        pontos <- pontos %>%
          arrange(ordem_original)
        
        ordem <- pontos$ordem_original
        
      } else {
        
        pontos <- pontos %>%
          arrange(ordem_otimizada)
        
        ordem <- pontos$ordem_otimizada
      }
      
      lat_linha <- c(
        escola$lat,
        pontos$lat,
        escola$lat
      )
      
      lon_linha <- c(
        escola$lon,
        pontos$lon,
        escola$lon
      )
      
      cor <- pal(r)
      
      m <- m %>%
        addPolylines(
          lng = lon_linha,
          lat = lat_linha,
          color = cor,
          weight = 3,
          opacity = 0.8,
          group = r,
          label = paste(r, " - sequência")
        ) %>%
        addCircleMarkers(
          lng = pontos$lon,
          lat = pontos$lat,
          radius = 6,
          color = "white",
          weight = 1.5,
          fillColor = cor,
          fillOpacity = 0.9,
          popup = paste0(
            "<b>", pontos$id, "</b><br>",
            r, "<br>",
            "Parada: ", ordem
          ),
          label = pontos$id,
          group = r
        )
    }
    
    m %>%
      addLayersControl(
        overlayGroups = rotas,
        options = layersControlOptions(
          collapsed = TRUE
        )
      ) %>%
      setView(
        lng = escola$lon,
        lat = escola$lat,
        zoom = 12
      )
  }
  
  output$mapa_antes <- renderLeaflet({
    construir_mapa("antes")
  })
  
  output$mapa_depois <- renderLeaflet({
    construir_mapa("depois")
  })
  
  # ==========================================================
  # GRÁFICO DE DISTÂNCIA
  # ==========================================================
  
  output$grafico_distancia <- renderPlot({
    
    df <- resumo_filtrado()
    
    dados_grafico <- df %>%
      select(
        rota,
        `Antes` = antes_km,
        `Depois` = depois_km
      ) %>%
      pivot_longer(
        cols = c("Antes", "Depois"),
        names_to = "cenario",
        values_to = "distancia"
      )
    
    ggplot(
      dados_grafico,
      aes(
        x = rota,
        y = distancia,
        fill = cenario
      )
    ) +
      geom_col(
        position = "dodge",
        width = 0.7
      ) +
      scale_fill_manual(
        values = c(
          "Antes" = "#94a3b8",
          "Depois" = "#2563eb"
        )
      ) +
      labs(
        x = NULL,
        y = "Distância (km)",
        fill = "Cenário"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "bottom",
        panel.grid.minor = element_blank()
      )
  })
  
  # ==========================================================
  # GRÁFICO DE OCUPAÇÃO
  # ==========================================================
  
  output$grafico_ocupacao <- renderPlot({
    
    df <- resumo_filtrado()
    
    ggplot(
      df,
      aes(
        x = rota,
        y = ocupacao_pct
      )
    ) +
      geom_col(
        fill = "#0f766e",
        width = 0.65
      ) +
      geom_text(
        aes(
          label = paste0(
            round(ocupacao_pct, 1),
            "%"
          )
        ),
        vjust = -0.4,
        size = 4
      ) +
      scale_y_continuous(
        limits = c(0, 115),
        breaks = seq(0, 100, 20)
      ) +
      labs(
        x = NULL,
        y = "Ocupação (%)"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.minor = element_blank()
      )
  })
  
  # ==========================================================
  # TABELA ECONÔMICA
  # ==========================================================
  
  output$tabela_economia <- renderTable({
    
    df <- resumo_filtrado()
    
    antes <- sum(df$antes_km)
    depois <- sum(df$depois_km)
    
    economia <- antes - depois
    
    custo_km <- input$custo_km
    dias <- input$dias_mes
    
    data.frame(
      Indicador = c(
        "Distância inicial diária",
        "Distância otimizada diária",
        "Economia diária",
        "Redução percentual",
        "Economia estimada diária",
        "Economia estimada mensal"
      ),
      Resultado = c(
        paste0(round(antes, 2), " km"),
        paste0(round(depois, 2), " km"),
        paste0(round(economia, 2), " km"),
        paste0(
          round(
            ifelse(antes > 0, economia / antes * 100, 0),
            2
          ),
          "%"
        ),
        paste0(
          "R$ ",
          format(
            economia * custo_km,
            big.mark = ".",
            decimal.mark = ",",
            nsmall = 2
          )
        ),
        paste0(
          "R$ ",
          format(
            economia * custo_km * dias,
            big.mark = ".",
            decimal.mark = ",",
            nsmall = 2
          )
        )
      )
    )
    
  }, striped = TRUE, bordered = FALSE, spacing = "m")
  
  # ==========================================================
  # TABELA DE ORDEM DE EMBARQUE
  # ==========================================================
  
  output$tabela_paradas <- renderDT({
    
    df <- rotas_filtradas() %>%
      mutate(
        ordem_otimizada = as.integer(ordem_otimizada)
      ) %>%
      arrange(rota, ordem_original) %>%
      select(
        Ônibus = rota,
        Aluno = id,
        Bairro = bairro,
        `Ordem inicial` = ordem_original,
        `Ordem otimizada` = ordem_otimizada,
        Latitude = lat,
        Longitude = lon
      )
    
    datatable(
      df,
      rownames = FALSE,
      filter = "top",
      extensions = "Buttons",
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        dom = "Bfrtip",
        buttons = c("copy", "csv", "excel")
      )
    )
    
  })
  
  # ==========================================================
  # DOWNLOAD
  # ==========================================================
  
  output$download_csv <- downloadHandler(
    
    filename = function() {
      paste0(
        "RouteLab_comparacao_",
        Sys.Date(),
        ".csv"
      )
    },
    
    content = function(file) {
      
      df <- rotas_filtradas() %>%
        arrange(rota, ordem_otimizada) %>%
        select(
          rota,
          id,
          bairro,
          ordem_original,
          ordem_otimizada,
          lat,
          lon
        )
      
      write.csv(
        df,
        file,
        row.names = FALSE,
        fileEncoding = "UTF-8"
      )
    }
  )
}


# ============================================================
# 8. EXECUÇÃO
# ============================================================

shinyApp(ui = ui, server = server)
