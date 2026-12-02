# ==============================================================================
# app.R
# Aplicativo Shiny para calculo de credenciamento docente PPGE (IMECC/UNICAMP)
# Suporta envio do Curriculo Lattes (.xml/.zip) ou entrada manual de artigos.
# author: "Letícia Santos Tavares RA205470; Maria Luiza dos Santos de Queiroz RA183314; Letícia da Costa Venancio RA250125; Fernanda Caputo Borges 277153 "
# ==============================================================================

library(shiny)
library(bslib)
library(DT)
library(DBI)
library(RSQLite)
library(xml2)

source("R/lattes_parser.R")

DB_PATH <- "data/rankings.db"

ACCESS_PASSWORD <- Sys.getenv("PPGE_ACCESS_PASSWORD", unset = "IMECC2026")

format_num_br <- function(x, digits = 4) {
  ifelse(is.na(x), "-", formatC(round(x, digits), digits = digits, format = "f", decimal.mark = ","))
}

load_scimago_metadata <- function(db_path = DB_PATH) {
  if (!file.exists(db_path)) {
    return(list(areas = character(0), journals = data.frame()))
  }
  con <- dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
  on.exit(dbDisconnect(con), add = TRUE)

  areas <- dbGetQuery(con, "SELECT DISTINCT area FROM rankings ORDER BY area")$area
  journals <- dbGetQuery(
    con,
    "SELECT
       v.id_revista AS SourceId,
       v.titulo_referencia AS Title,
       COALESCE(GROUP_CONCAT(ri.issn, ', '), '') AS Issn
     FROM revistas v
     JOIN revista_elegibilidade e ON e.id_revista = v.id_revista
     LEFT JOIN revista_issn ri ON ri.id_revista = v.id_revista
     WHERE e.valido = 1
     GROUP BY v.id_revista, v.titulo_referencia
     ORDER BY v.titulo_referencia"
  )
  list(areas = areas, journals = journals)
}

META <- load_scimago_metadata()
AVAILABLE_AREAS <- META$areas
JOURNAL_CHOICES <- if (nrow(META$journals) > 0) {
  setNames(
    as.character(META$journals$SourceId),
    paste0(META$journals$Title, ifelse(nzchar(META$journals$Issn), paste0(" [ISSN: ", META$journals$Issn, "]"), ""))
  )
} else {
  character(0)
}

app_theme <- bs_theme(
  version = 5,
  bootswatch = "litera",
  primary = "#0F4C81",
  "card-border-color" = "#E3E8EF"
)

ui <- page_fluid(
  theme = app_theme,
  tags$head(tags$style(HTML("
    body {
      background-color: #F4F7FB;
      font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif;
    }
    .bslib-page-sidebar > .navbar {
      background: linear-gradient(90deg, #0F4C81 0%, #165B96 100%) !important;
      color: #FFFFFF !important;
      border-bottom: none !important;
      box-shadow: 0 2px 8px rgba(15, 76, 129, 0.16);
      padding-top: 0.6rem;
      padding-bottom: 0.6rem;
    }
    .bslib-page-sidebar > .navbar .navbar-brand {
      color: #FFFFFF !important;
      font-weight: 600;
      font-size: 1.05rem;
      width: 100%;
    }
    .bslib-sidebar-layout > .sidebar {
      border-right: 1px solid #E2E8F0 !important;
      box-shadow: 2px 0 10px rgba(15, 23, 42, 0.03);
    }
    .nav-tabs .nav-link {
      font-weight: 500;
      color: #475569;
    }
    .nav-tabs .nav-link.active {
      color: #0F4C81 !important;
      font-weight: 600;
      border-bottom: 2px solid #0F4C81 !important;
    }
    .card {
      box-shadow: 0 2px 10px rgba(15, 23, 42, 0.04);
      border-radius: 10px !important;
    }
    .metric-strip {
      background: #FFFFFF;
      border: 1px solid #E2E8F0;
      border-left: 4px solid #0F4C81;
      border-radius: 10px;
      padding: 16px 22px;
      margin-bottom: 16px;
      box-shadow: 0 2px 10px rgba(15, 23, 42, 0.04);
    }
    .metric-label {
      font-size: 0.74rem;
      color: #64748B;
      font-weight: 600;
      text-transform: uppercase;
      letter-spacing: .05em;
    }
    .metric-val {
      font-size: 1.5rem;
      font-weight: 700;
      color: #0F172A;
      line-height: 1.25;
    }
    .badge-apto {
      display: inline-block;
      background: #DCFCE7;
      color: #166534;
      border: 1px solid #BBF7D0;
      padding: 5px 14px;
      border-radius: 999px;
      font-weight: 600;
      font-size: 0.92rem;
    }
    .badge-nao {
      display: inline-block;
      background: #FEE2E2;
      color: #991B1B;
      border: 1px solid #FECACA;
      padding: 5px 14px;
      border-radius: 999px;
      font-weight: 600;
      font-size: 0.92rem;
    }
    table.dataTable td, table.dataTable th {
      vertical-align: middle !important;
      font-size: 0.88rem;
    }
    .dt-nowrap-col {
      white-space: nowrap !important;
    }
  "))),
  uiOutput("root_ui")
)

server <- function(input, output, session) {
  authenticated <- reactiveVal(FALSE)
  login_error <- reactiveVal(NULL)

  # Estado unificado da entrada atual (pode vir do XML ou do formulario manual)
  current_input <- reactiveVal(NULL)
  manual_list <- reactiveVal(data.frame(
    article_id = integer(0),
    article_title = character(0),
    pub_year = integer(0),
    journal_title = character(0),
    issn_raw = character(0),
    issn_norm = character(0),
    journal_norm = character(0),
    doi = character(0),
    stringsAsFactors = FALSE
  ))

  output$root_ui <- renderUI({
    if (!authenticated()) {
      return(
        div(
          class = "container d-flex justify-content-center align-items-center",
          style = "min-height: 92vh;",
          card(
            style = "max-width: 420px; width: 100%;",
            card_header(
              class = "bg-primary text-white text-center py-3",
              h5(class = "mb-0", "Credenciamento Docente PPGE"),
              tags$small("IMECC — UNICAMP")
            ),
            card_body(
              p(class = "text-muted small", "Acesso restrito aos docentes do IMECC."),
              passwordInput("access_pwd", "Senha de acesso:", placeholder = "Digite a senha"),
              uiOutput("login_msg"),
              actionButton("btn_login", "Entrar", class = "btn-primary w-100 mt-1"),
              hr(),
              tags$small(class = "text-muted", "Utilize a senha institucional fornecida pela coordenação do IMECC.")
            )
          )
        )
      )
    }

    page_sidebar(
      title = div(
        class = "d-flex justify-content-between align-items-center w-100",
        span("Credenciamento Docente PPGE — IMECC / UNICAMP"),
        div(
          class = "d-flex gap-2",
          actionButton("btn_rules", "Regras", icon = icon("circle-info"), class = "btn-sm btn-outline-light"),
          actionButton("btn_logout", "Sair", icon = icon("right-from-bracket"), class = "btn-sm btn-outline-light")
        )
      ),
      theme = app_theme,
      sidebar = sidebar(
        width = 340,
        bg = "#FFFFFF",
        h6(class = "fw-bold text-primary mb-2", "1. Condições do Docente"),
        numericInput("ref_year", "Ano da solicitação", value = 2026, min = 2022, max = 2030, step = 1),
        radioButtons(
          "teve_licenca",
          "Teve alguma licença?",
          choices = c("Não" = "nao", "Sim" = "sim"),
          selected = "nao",
          inline = TRUE
        ),
        conditionalPanel(
          condition = "input.teve_licenca == 'sim'",
          div(
            class = "p-2 mb-2 bg-light border rounded small",
            tags$strong("Selecione uma ou ambas:"),
            checkboxInput(
              "lic_parentalidade",
              "Parentalidade (+50% → +2 anos por licença)",
              value = TRUE
            ),
            conditionalPanel(
              condition = "input.lic_parentalidade == true",
              numericInput(
                "n_parentalidade",
                "Quantidade de licenças por parentalidade",
                value = 1,
                min = 1,
                max = 5,
                step = 1
              )
            ),
            checkboxInput(
              "lic_medica",
              "Licença médica (por duração)",
              value = FALSE
            ),
            conditionalPanel(
              condition = "input.lic_medica == true",
              numericInput("lic_medica_meses", "Duração da licença médica (meses)", value = 12, min = 1, max = 60, step = 1)
            )
          )
        ),
        radioButtons(
          "e_pcd",
          "É PcD ou possui cônjuge/dependente PcD?",
          choices = c("Não" = "nao", "Sim" = "sim"),
          selected = "nao",
          inline = TRUE
        ),
        uiOutput("window_preview"),
        hr(),
        h6(class = "fw-bold text-primary mb-2", "2. Submissão para Cálculo"),
        radioButtons(
          "input_mode",
          "Como deseja enviar?",
          choices = c(
            "Currículo Lattes completo (.xml / .zip)" = "lattes",
            "Informar artigo(s) específico(s)" = "manual"
          ),
          selected = "lattes"
        ),

        # Modo A: Upload do Lattes
        conditionalPanel(
          condition = "input.input_mode == 'lattes'",
          fileInput(
            "lattes_file",
            "Arquivo do Lattes",
            accept = c(".xml", ".zip"),
            buttonLabel = "Escolher arquivo",
            placeholder = "Nenhum arquivo"
          ),
          tags$small(class = "text-muted d-block mb-2", "No Lattes (CNPq): clique em Exportar > XML.")
        ),

        # Modo B: Artigos especificos (1 a 4+)
        conditionalPanel(
          condition = "input.input_mode == 'manual'",
          textInput("manual_docente", "Seu nome", placeholder = "Ex.: Prof. João Silva"),
          numericInput("manual_pub_year", "Ano de publicação do artigo", value = 2024, min = 2005, max = 2026, step = 1),
          selectizeInput(
            "manual_journal_pick",
            "Revista / Periódico (busque por nome ou ISSN)",
            choices = NULL,
            options = list(
              placeholder = "Digite nome ou ISSN da revista...",
              create = TRUE,
              maxOptions = 30
            )
          ),
          textInput("manual_art_title", "Título do artigo (opcional)", placeholder = "Ex.: Asymptotic Analysis..."),
          div(
            class = "d-flex gap-2 mb-2",
            actionButton("btn_add_article", "Adicionar", icon = icon("plus"), class = "btn-primary btn-sm flex-fill"),
            actionButton("btn_clear_manual", "Limpar", class = "btn-outline-secondary btn-sm")
          ),
          uiOutput("manual_list_summary")
        )
      ),

      # Area principal limpa com 3 abas
      uiOutput("main_content")
    )
  })

  # Atualiza autocompletar de revistas apos autenticacao
  observeEvent(authenticated(), {
    if (isTRUE(authenticated())) {
      updateSelectizeInput(
        session,
        "manual_journal_pick",
        choices = JOURNAL_CHOICES,
        selected = character(0),
        server = TRUE
      )
    }
  })

  # Modal de Regras (tira texto pesado das abas principais)
  observeEvent(input$btn_rules, {
    showModal(modalDialog(
      title = "Regras de Credenciamento — PPGE (IMECC / UNICAMP)",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Fechar"),
      tags$ul(
        tags$li(tags$strong("Base válida:"), " apenas periódicos indexados no Scimago Journal Rank (SJR)."),
        tags$li(tags$strong("Maior percentil:"), " para uma mesma revista vale o maior percentil dos últimos 4 anos e entre todas as suas áreas."),
        tags$li(tags$strong("Pontuação mínima:"), " soma ≥ ", tags$strong("1,25"), " usando até ", tags$strong("4 artigos"), " com percentil individual ", tags$strong("pᵢ ≥ 0,25"), "."),
        tags$li(tags$strong("Ampliações de prazo:"), " parentalidade (+2 anos por licença de parentalidade), PcD (+50% → +2 anos) e licença médica (soma os meses informados).")
      )
    ))
  })

  # --- Autenticacao ---
  observeEvent(input$btn_login, {
    if (identical(input$access_pwd, ACCESS_PASSWORD)) {
      login_error(NULL)
      authenticated(TRUE)
    } else {
      login_error("Senha incorreta.")
    }
  })

  observeEvent(input$btn_logout, {
    authenticated(FALSE)
  })

  output$login_msg <- renderUI({
    err <- login_error()
    if (is.null(err)) return(NULL)
    div(class = "alert alert-danger py-2 small mb-2", err)
  })

  # --- Janela de avaliacao ---
  window_info <- reactive({
    has_lic <- identical(input$teve_licenca, "sim")
    par_count <- if (has_lic && isTRUE(input$lic_parentalidade)) {
      max(1L, ifelse(is.null(input$n_parentalidade) || is.na(input$n_parentalidade), 1L, as.integer(input$n_parentalidade)))
    } else {
      0L
    }
    med_meses <- if (has_lic && isTRUE(input$lic_medica) && !is.null(input$lic_medica_meses)) {
      input$lic_medica_meses
    } else {
      0L
    }
    compute_evaluation_window(
      ref_year = ifelse(is.null(input$ref_year), 2026L, input$ref_year),
      n_parentalidade = par_count,
      pcd = identical(input$e_pcd, "sim"),
      licenca_medica_meses = med_meses,
      include_ref_year = FALSE
    )
  })

  output$window_preview <- renderUI({
    w <- window_info()
    div(
      class = "small text-muted mt-1",
      tags$strong("Janela considerada: "),
      paste0(w$pub_start_year, "–", w$pub_end_year, " (", w$total_years, " anos)")
    )
  })

  # --- Entrada via Lattes XML/ZIP ---
  observeEvent(input$lattes_file, {
    req(input$lattes_file)
    tryCatch({
      res <- parse_lattes_file(input$lattes_file$datapath)
      current_input(list(
        nome_docente = res$nome_docente,
        articles = res$articles,
        origem = paste0("Lattes: ", input$lattes_file$name)
      ))
    }, error = function(e) {
      showNotification(paste("Erro ao ler o arquivo:", e$message), type = "error", duration = 8)
    })
  })

  # --- Entrada manual de artigos ---
  observeEvent(input$btn_add_article, {
    pick <- trimws(ifelse(is.null(input$manual_journal_pick), "", input$manual_journal_pick))
    if (!nzchar(pick)) {
      showNotification("Selecione ou digite o nome/ISSN de uma revista.", type = "warning")
      return()
    }
    yr <- as.integer(input$manual_pub_year)
    if (is.na(yr)) {
      showNotification("Informe um ano válido.", type = "warning")
      return()
    }

    idx <- match(pick, as.character(META$journals$SourceId))
    if (!is.na(idx)) {
      j_title <- META$journals$Title[idx]
      j_issn_full <- META$journals$Issn[idx]
      first_issn <- trimws(strsplit(j_issn_full, ",")[[1]][1])
    } else {
      j_title <- pick
      first_issn <- if (grepl("^[0-9]{4}-?[0-9]{3}[0-9Xx]$", pick)) pick else ""
    }

    df <- manual_list()
    new_id <- if (nrow(df) == 0) 1L else max(df$article_id) + 1L
    art_title <- trimws(ifelse(is.null(input$manual_art_title), "", input$manual_art_title))
    if (!nzchar(art_title)) art_title <- paste0("Artigo em ", j_title, " (", yr, ")")

    new_row <- data.frame(
      article_id = new_id,
      article_title = art_title,
      pub_year = yr,
      journal_title = j_title,
      issn_raw = first_issn,
      issn_norm = normalize_issn(first_issn),
      journal_norm = normalize_text(j_title),
      doi = "",
      stringsAsFactors = FALSE
    )

    updated <- rbind(df, new_row)
    manual_list(updated)

    doc_name <- trimws(ifelse(is.null(input$manual_docente), "", input$manual_docente))
    if (!nzchar(doc_name)) doc_name <- "Docente (Entrada Manual)"
    current_input(list(
      nome_docente = doc_name,
      articles = updated,
      origem = "Informado manualmente"
    ))
    updateTextInput(session, "manual_art_title", value = "")
  })

  observeEvent(input$btn_clear_manual, {
    manual_list(manual_list()[0, , drop = FALSE])
    if (identical(input$input_mode, "manual")) current_input(NULL)
  })

  observeEvent(input$manual_docente, {
    if (identical(input$input_mode, "manual") && nrow(manual_list()) > 0) {
      doc_name <- trimws(input$manual_docente)
      if (!nzchar(doc_name)) doc_name <- "Docente (Entrada Manual)"
      current_input(list(
        nome_docente = doc_name,
        articles = manual_list(),
        origem = "Informado manualmente"
      ))
    }
  })

  output$manual_list_summary <- renderUI({
    df <- manual_list()
    if (nrow(df) == 0) return(tags$small(class = "text-muted", "Nenhum artigo adicionado ainda."))
    div(
      class = "small bg-light border rounded p-2",
      tags$strong(nrow(df), " artigo(s) adicionado(s):"),
      tags$ul(
        class = "mb-0 ps-3",
        lapply(seq_len(nrow(df)), function(i) {
          tags$li(paste0(df$pub_year[i], " — ", df$journal_title[i]))
        })
      )
    )
  })

  # --- Avaliacao ---
  final_eval <- reactive({
    inp <- current_input()
    if (is.null(inp)) return(NULL)
    evaluate_credenciamento(
      articles_df = inp$articles,
      db_path = DB_PATH,
      window_info = window_info()
    )
  })

  # --- Conteudo Principal ---
  output$main_content <- renderUI({
    inp <- current_input()
    ev <- final_eval()

    tabs_panel <- navset_card_tab(
      id = "main_tabs",
      nav_panel(
        "Meu Resultado",
        if (is.null(ev)) {
          div(
            class = "text-center py-5 px-3",
            h5("Nenhum currículo ou artigo enviado ainda"),
            p(
              class = "text-muted mb-0",
              "Preencha as condições no Passo 1 à esquerda e envie seu Currículo Lattes (.xml/.zip) ou informe artigos manualmente no Passo 2."
            )
          )
        } else {
          tagList(
            div(
              class = "d-flex justify-content-between align-items-center mt-2 mb-3",
              div(
                tags$strong(inp$nome_docente),
                tags$span(class = "text-muted small ms-2", paste0("(", inp$origem, ")"))
              ),
              checkboxInput("show_all_articles", "Mostrar também artigos fora do Top 4", value = FALSE)
            ),
            DTOutput("table_result"),
            div(
              class = "mt-2 text-end",
              downloadButton("download_csv", "Baixar tabela (.csv)", class = "btn-sm btn-outline-secondary")
            )
          )
        }
      ),
      nav_panel(
        "Análise por Área",
        if (is.null(ev)) {
          p(class = "text-muted py-4 text-center", "Envie um currículo ou artigo para comparar o máximo das áreas com a melhor área específica.")
        } else {
          best_area_lbl <- if (is.na(ev$best_specific_area)) "Nenhuma" else ev$best_specific_area
          tagList(
            div(
              class = "row g-3 mt-1 mb-3",
              div(class = "col-md-4", div(class = "metric-strip mb-0",
                div(class = "metric-label", "Máximo das Áreas (Nota Geral)"),
                div(class = "metric-val", format_num_br(ev$total_score, 4))
              )),
              div(class = "col-md-4", div(class = "metric-strip mb-0",
                div(class = "metric-label", paste0("Área Específica: ", best_area_lbl)),
                div(class = "metric-val", format_num_br(ev$best_specific_score, 4))
              )),
              div(class = "col-md-4", div(class = "metric-strip mb-0",
                div(class = "metric-label", "Diferença (Geral − Específica)"),
                div(class = "metric-val text-success", paste0("+", format_num_br(max(0, ev$area_diff), 4)))
              ))
            ),
            h6("Comparação artigo por artigo"),
            DTOutput("table_comparison"),
            hr(),
            h6("Pontuação simulada em cada Área do Conhecimento"),
            DTOutput("table_areas")
          )
        }
      ),
      nav_panel(
        "Onde Publicar",
        uiOutput("publishing_advisor_banner"),
        div(
          class = "row g-2 my-2",
          div(
            class = "col-md-4",
            selectInput(
              "rec_area",
              "Área",
              choices = c("Todas as Áreas" = "ALL", AVAILABLE_AREAS),
              selected = if ("Mathematics" %in% AVAILABLE_AREAS) "Mathematics" else "ALL"
            )
          ),
          div(
            class = "col-md-3",
            selectInput(
              "rec_year",
              "Ano SCImago",
              choices = c("Maior percentil (2022–2025)" = "MAX", "2025", "2024", "2023", "2022"),
              selected = "MAX"
            )
          ),
          div(
            class = "col-md-2",
            numericInput("rec_min_pct", "Percentil mín.", value = 0.25, min = 0.25, max = 1, step = 0.05)
          ),
          div(
            class = "col-md-3",
            textInput("rec_search", "Buscar revista ou ISSN", placeholder = "Nome ou ISSN...")
          )
        ),
        DTOutput("table_best_journals")
      )
    )

    if (is.null(ev)) {
      return(tabs_panel)
    }

    w <- ev$window
    status_badge <- if (ev$aprovado) {
      span(class = "badge-apto", "APTO PARA CREDENCIAMENTO (≥ 1,25)")
    } else {
      span(class = "badge-nao", "NÃO APTO PARA CREDENCIAMENTO (< 1,25)")
    }

    tagList(
      div(
        class = "metric-strip",
        div(
          class = "row align-items-center text-center text-md-start g-3",
          div(class = "col-md-3",
            div(class = "metric-label mb-1", "Situação"),
            status_badge
          ),
          div(class = "col-md-3",
            div(class = "metric-label", "Nota Final (Top 4)"),
            div(class = "metric-val", format_num_br(ev$total_score, 4), tags$small(class = "text-muted fw-normal fs-6 ms-1", "/ 1,25"))
          ),
          div(class = "col-md-3",
            div(class = "metric-label", "Janela Avaliada"),
            div(class = "metric-val fs-5", paste0(w$pub_start_year, "–", w$pub_end_year, " (", w$total_years, " anos)"))
          ),
          div(class = "col-md-3",
            div(class = "metric-label", "Artigos Elegíveis (p ≥ 0,25)"),
            div(class = "metric-val fs-5", paste0(ev$valid_count, " de ", nrow(ev$articles_evaluated)))
          )
        )
      ),
      tabs_panel
    )
  })

  # --- Tabelas ---
  format_articles_table <- function(df) {
    if (nrow(df) == 0) {
      return(data.frame(Mensagem = "Nenhum artigo encontrado nesta janela."))
    }
    data.frame(
      `Ano` = df$pub_year,
      `Artigo` = df$article_title,
      `Periódico` = ifelse(is.na(df$scimago_title), df$journal_title, df$scimago_title),
      `ISSN` = ifelse(nzchar(df$issn_raw), df$issn_raw, "-"),
      `SJR` = format_num_br(df$SJR, 3),
      `Percentil (0–1)` = format_num_br(df$percentile, 4),
      `Quartil` = ifelse(is.na(df$quartile), "-", df$quartile),
      `Melhor Área` = ifelse(is.na(df$best_area), "-", df$best_area),
      `Ano SJR` = ifelse(is.na(df$sjr_year), "-", as.character(df$sjr_year)),
      `Status` = df$status_artigo,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }

  output$table_result <- renderDT({
    req(final_eval())
    ev <- final_eval()
    df <- if (isTRUE(input$show_all_articles)) ev$articles_evaluated else ev$top4_articles
    tbl <- format_articles_table(df)
    col_defs <- if (ncol(tbl) >= 10) {
      list(list(className = "dt-nowrap-col", targets = c(0, 3, 4, 5, 6, 8, 9)))
    } else {
      list()
    }
    datatable(
      tbl,
      options = list(pageLength = 10, dom = "tip", scrollX = TRUE, columnDefs = col_defs),
      rownames = FALSE
    )
  })

  output$table_comparison <- renderDT({
    req(final_eval())
    cdf <- final_eval()$comparison_df
    if (nrow(cdf) == 0) return(datatable(data.frame(Mensagem = "Sem artigos encontrados no SCImago.")))
    out <- data.frame(
      `Ano` = cdf$pub_year,
      `Periódico` = cdf$journal_title,
      `Melhor Área` = cdf$best_any_area,
      `Percentil Máx.` = format_num_br(cdf$max_any_percentile, 4),
      `Área Específica` = cdf$specific_area,
      `Percentil na Área` = format_num_br(cdf$specific_area_percentile, 4),
      `Diferença (Δ)` = format_num_br(cdf$diferenca, 4),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    datatable(out, options = list(pageLength = 10, dom = "tip", scrollX = TRUE), rownames = FALSE)
  })

  output$table_areas <- renderDT({
    req(final_eval())
    adf <- final_eval()$area_scores
    if (nrow(adf) == 0) return(datatable(data.frame(Mensagem = "Nenhum periódico encontrado no SCImago.")))
    out <- data.frame(
      `Área do Conhecimento` = adf$area,
      `Artigos` = adf$total_artigos_na_area,
      `Elegíveis` = adf$artigos_validos,
      `Pontuação na Área` = format_num_br(adf$pontuacao_area, 4),
      `Status` = adf$status_area,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    datatable(out, options = list(pageLength = 10, dom = "tip", scrollX = TRUE), rownames = FALSE)
  })

  output$publishing_advisor_banner <- renderUI({
    ev <- final_eval()
    if (is.null(ev)) {
      return(p(class = "text-muted small mt-2", "Explore abaixo as revistas mais bem ranqueadas no SCImago por área."))
    }
    sc <- ev$total_score
    top4 <- ev$top4_articles
    valid_pts <- sort(top4$effective_points[top4$qualifies], decreasing = FALSE)
    msg <- if (sc >= 1.25) {
      paste0("Sua pontuação atual é ", format_num_br(sc, 4), " (Apto para credenciamento).")
    } else {
      needed_one <- if (length(valid_pts) < 4) 1.25 - sc else 1.25 - (sc - valid_pts[1])
      needed_one <- max(0.25, needed_one)
      if (needed_one <= 1.0) {
        paste0("Faltam ", format_num_br(1.25 - sc, 4), " pontos. Com 1 novo artigo em revista com percentil ≥ ", format_num_br(needed_one, 4), " você atinge 1,25.")
      } else {
        paste0("Sua pontuação é ", format_num_br(sc, 4), ". Serão necessários 2 ou mais artigos com percentil ≥ 0,25 para atingir 1,25.")
      }
    }
    div(class = "alert alert-info py-2 mt-2 mb-2 small", tags$strong("Meta de publicação: "), msg)
  })

  output$table_best_journals <- renderDT({
    con <- dbConnect(RSQLite::SQLite(), DB_PATH, flags = RSQLite::SQLITE_RO)
    on.exit(dbDisconnect(con), add = TRUE)

    min_pct <- max(0.25, ifelse(is.null(input$rec_min_pct) || is.na(input$rec_min_pct), 0.25, input$rec_min_pct))
    q <- trimws(ifelse(is.null(input$rec_search), "", input$rec_search))
    q_issn <- normalize_issn(q)
    area_clause <- if (identical(input$rec_area, "ALL")) "" else "AND r.area = :area"
    search_clause <- if (nchar(q) >= 2) {
      "AND (LOWER(v.titulo_referencia) LIKE :title_pat OR (LENGTH(:issn_pat) >= 4 AND EXISTS (SELECT 1 FROM revista_issn ri WHERE ri.id_revista = v.id_revista AND ri.issn LIKE :issn_pat)))"
    } else {
      ""
    }

    if (identical(input$rec_year, "MAX")) {
      sql <- paste0("
        WITH ranked_journals AS (
          SELECT
            v.titulo_referencia AS Periodico,
            COALESCE((SELECT GROUP_CONCAT(ri.issn, ', ') FROM revista_issn ri WHERE ri.id_revista = v.id_revista), '-') AS Issn,
            r.area AS Area,
            ROUND(p.nota_rank, 6) AS Percentil,
            p.sjr AS SJR,
            r.ano AS Ano_Pico,
            CASE
              WHEN p.nota_rank >= 0.75 THEN 'Q1'
              WHEN p.nota_rank >= 0.50 THEN 'Q2'
              ELSE 'Q3'
            END AS Quartil,
            ROW_NUMBER() OVER (
              PARTITION BY p.id_revista, r.area
              ORDER BY p.nota_rank DESC, p.sjr DESC, r.ano DESC
            ) AS rn
          FROM periodicos p
          JOIN rankings r ON r.id_ranking = p.id_ranking
          JOIN revistas v ON v.id_revista = p.id_revista
          WHERE p.nota_rank >= :min_pct
            AND p.sjr IS NOT NULL
          ", area_clause, "
          ", search_clause, "
        )
        SELECT Periodico, Issn, Area, Percentil, SJR, Ano_Pico, Quartil
        FROM ranked_journals
        WHERE rn = 1
        ORDER BY Percentil DESC, SJR DESC
        LIMIT 200
      ")
      params <- list(min_pct = min_pct)
    } else {
      sql <- paste0("
        SELECT
          v.titulo_referencia AS Periodico,
          COALESCE((SELECT GROUP_CONCAT(ri.issn, ', ') FROM revista_issn ri WHERE ri.id_revista = v.id_revista), '-') AS Issn,
          r.area AS Area,
          ROUND(p.nota_rank, 6) AS Percentil,
          p.sjr AS SJR,
          r.ano AS Ano,
          CASE
            WHEN p.nota_rank >= 0.75 THEN 'Q1'
            WHEN p.nota_rank >= 0.50 THEN 'Q2'
            ELSE 'Q3'
          END AS Quartil
        FROM periodicos p
        JOIN rankings r ON r.id_ranking = p.id_ranking
        JOIN revistas v ON v.id_revista = p.id_revista
        WHERE r.ano = :yr
          AND p.nota_rank >= :min_pct
          AND p.sjr IS NOT NULL
        ", area_clause, "
        ", search_clause, "
        ORDER BY Percentil DESC, SJR DESC
        LIMIT 200
      ")
      params <- list(yr = as.integer(input$rec_year), min_pct = min_pct)
    }

    if (!identical(input$rec_area, "ALL")) params$area <- input$rec_area
    if (nchar(q) >= 2) {
      params$title_pat <- paste0("%", tolower(q), "%")
      params$issn_pat <- paste0("%", q_issn, "%")
    }

    res <- dbGetQuery(con, sql, params = params)
    if (nrow(res) > 0) {
      res$Percentil <- format_num_br(res$Percentil, 4)
      res$SJR <- format_num_br(res$SJR, 3)
    }
    datatable(res, options = list(pageLength = 12, scrollX = TRUE), rownames = FALSE)
  })

  output$download_csv <- downloadHandler(
    filename = function() paste0("credenciamento_ppge_", Sys.Date(), ".csv"),
    content = function(file) {
      req(final_eval())
      write.csv(format_articles_table(final_eval()$articles_evaluated), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
}

shinyApp(ui = ui, server = server)
