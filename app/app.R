library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(scales)
library(DT)
library(munsell) # 確保 WebR 順利編譯底層色彩運算邏輯

# 1. 載入新模型與數據
model <- readRDS("new_win_model.rds")
historical_data <- readRDS("new_full_data.rds")

# 2. UI 介面
ui <- page_navbar(
  title = "Oscar Business AI",
  id = "nav_tabs",
  fillable = FALSE,
  theme = bs_theme(
    version = 5,
    preset = "darkly", 
    bg = "#121212", fg = "#E0E0E0", primary = "#D4AF37"
  ),
  
  footer = tags$footer(
    style = "text-align: center; font-size: 0.85em; color: #888; padding: 12px; background-color: #000000; border-top: 1px solid #333; width: 100%;",
    textOutput("footer_text", inline = TRUE)
  ),
  
  sidebar = sidebar(
    title = "Decision Control",
    width = 300,
    
    selectInput("lang", "Language", choices = c("EN" = "en", "繁中" = "zh"), selected = "en"),
    
    selectInput("era", "Era", 
                choices = c("Modern Era" = "Modern Era", 
                            "Classic Era" = "Classic Era", 
                            "Golden Age" = "Golden Age")),
    
    sliderInput("imdb", "IMDb Score", min = 1, max = 10, value = 8, step = 0.5),
    
    hr(style = "border-top: 1px solid #444;"),
    h6(textOutput("lang_feat_title", inline = TRUE), style = "color: #D4AF37;"),
    numericInput("noms", "Historical Nominations:", value = 1, min = 0),
    numericInput("wins", "Historical Wins:", value = 1, min = 0)
  ),
  
  # ==========================================
  # 頁籤 1：Strategy
  # ==========================================
  nav_panel(
    title = textOutput("tab_title_1", inline = TRUE),
    
    layout_columns(
      fill = FALSE,
      value_box(
        title = uiOutput("title_box1"),
        value = textOutput("win_prob"),
        showcase = bsicons::bs_icon("trophy"),
        theme = "primary"
      ),
      value_box(
        title = uiOutput("title_box2"),
        value = textOutput("roi"),
        showcase = bsicons::bs_icon("graph-up-arrow"),
        theme = "secondary"
      ),
      value_box(
        title = uiOutput("title_box3"),
        value = textOutput("profit"),
        showcase = bsicons::bs_icon("currency-dollar"),
        theme = "primary"
      ),
      value_box(
        title = uiOutput("title_box4"),
        value = textOutput("streaming"),
        showcase = bsicons::bs_icon("broadcast"),
        theme = "secondary"
      )
    ),
    
    layout_columns(
      col_widths = c(3, 4, 5),
      
      card(
        style = "border: 1px solid #D4AF37; background-color: #1a1a1a; min-height: 450px; margin-bottom: 20px;",
        card_header(textOutput("lang_ai_title", inline = TRUE), style = "color: #D4AF37; font-weight: bold; font-size: 0.9em;"),
        uiOutput("ai_advice")
      ),
      
      card(
        style = "min-height: 450px; margin-bottom: 20px;",
        card_header(textOutput("lang_plot_title", inline = TRUE), style = "font-size: 0.9em;"),
        plotOutput("density_plot", height = "380px"),
        full_screen = TRUE
      ),
      
      card(
        style = "min-height: 450px; margin-bottom: 20px;",
        card_header(textOutput("lang_waterfall_title", inline = TRUE), style = "font-size: 0.9em;"),
        plotOutput("waterfall_plot", height = "380px"),
        full_screen = TRUE
      )
    ),
    
    card(
      style = "background-color: transparent; border: none;",
      uiOutput("lang_insight")
    )
  ),
  
  # ==========================================
  # 頁籤 2：History
  # ==========================================
  nav_panel(
    title = textOutput("tab_title_2", inline = TRUE),
    card(
      card_header(textOutput("lang_hist_title", inline = TRUE)),
      DTOutput("history_table")
    )
  )
)

# 3. Server 邏輯
server <- function(input, output, session) {
  
  observe({
    if (input$lang == "zh") {
      updateSelectInput(session, "lang", label = "語系")
      updateSelectInput(session, "era", label = "年代")
      updateSliderInput(session, "imdb", label = "IMDb 評分")
      updateNumericInput(session, "noms", label = "歷史累積提名數:")
      updateNumericInput(session, "wins", label = "歷史累積得獎數:")
    } else {
      updateSelectInput(session, "lang", label = "Language")
      updateSelectInput(session, "era", label = "Era")
      updateSliderInput(session, "imdb", label = "IMDb Score")
      updateNumericInput(session, "noms", label = "Historical Nominations:")
      updateNumericInput(session, "wins", label = "Historical Wins:")
    }
  })
  
  i18n <- reactive({
    if (input$lang == "zh") {
      list(
        tab1 = "戰略模擬", tab2 = "數據歷史",
        b1 = "獲獎勝率", b2 = "投資報酬", b3 = "預估利潤", b4 = "串流潛力",
        tt1 = "根據年代賽制與候選人歷史戰績推算出的數學機率。",
        tt2 = "根據勝率帶動票房與授權費的模擬投資報酬率。",
        tt3 = "根據勝率帶動票房與授權費的模擬預估利潤。",
        tt4 = "受 IMDb 評分與作曲家歷史得獎光環驅動。",
        ft = "戰略特徵", pt = "歷史競爭落點", wf_title = "機率拆解 (Waterfall)",
        lx = "歷史累積提名數", ly = "密度",
        ll = "落選者", lw = "得獎者",
        wf_base = "年代基準", wf_noms = "提名影響", wf_wins = "得獎光環", wf_final = "最終勝率",
        footer = "數據來源：奧斯卡官方與 IMDb 歷史數據 | 法律警示：本工具僅供模擬用途，不構成財務建議。",
        insight = "💡 **戰略動線**：[左] AI 總結戰略狀態 ➡️ [中] 檢視虛線(Target)在歷史洪流中的相對位置 ➡️ [右] 透過綠色(加分)與紅色(減分)拆解機率結構。",
        hist_title = "歷屆奧斯卡完整數據庫 (1934-2026)",
        cols = c("年份", "電影名稱", "作曲家", "是否得獎 (1=是)", "累積提名", "累積得獎", "年代"),
        ai_title = "🤖 AI 總結"
      )
    } else {
      list(
        tab1 = "Strategy", tab2 = "History",
        b1 = "Win Probability", b2 = "Est. ROI", b3 = "Est. Profit", b4 = "Streaming Potential",
        tt1 = "Logistic regression output based on era constraints and historical track record.",
        tt2 = "Simulated return on investment driven directly by win probability.",
        tt3 = "Simulated financial profit driven directly by win probability.",
        tt4 = "Driven by IMDb quality and historical award halo.",
        ft = "Strategic Features", pt = "Historical Position", wf_title = "Prob. Attribution",
        lx = "Historical Nominations", ly = "Density",
        ll = "Losers", lw = "Winners",
        wf_base = "Era Base", wf_noms = "Noms Effect", wf_wins = "Wins Halo", wf_final = "Final Prob.",
        footer = "Data Source: Academy Awards & IMDb | Disclaimer: For simulation only, not financial advice.",
        insight = "💡 **Strategic Flow**: [Left] AI summary ➡️ [Middle] Target dashed line vs historical distribution ➡️ [Right] Waterfall breakdown of probability (Green=Gain, Red=Penalty).",
        hist_title = "Complete Oscar Database (1934-2026)",
        cols = c("Year", "Film", "Composer", "Is Winner (1=Yes)", "Hist. Noms", "Hist. Wins", "Era"),
        ai_title = "🤖 AI Summary"
      )
    }
  })
  
  output$title_box1 <- renderUI({
    tagList(span(i18n()$b1, style="margin-right: 5px;"), tooltip(bsicons::bs_icon("info-circle"), i18n()$tt1))
  })
  output$title_box2 <- renderUI({
    tagList(span(i18n()$b2, style="margin-right: 5px;"), tooltip(bsicons::bs_icon("info-circle"), i18n()$tt2))
  })
  output$title_box3 <- renderUI({
    tagList(span(i18n()$b3, style="margin-right: 5px;"), tooltip(bsicons::bs_icon("info-circle"), i18n()$tt3))
  })
  output$title_box4 <- renderUI({
    tagList(span(i18n()$b4, style="margin-right: 5px;"), tooltip(bsicons::bs_icon("info-circle"), i18n()$tt4))
  })
  
  output$tab_title_1 <- renderText({ i18n()$tab1 })
  output$tab_title_2 <- renderText({ i18n()$tab2 })
  output$lang_feat_title <- renderText({ i18n()$ft })
  output$lang_plot_title <- renderText({ i18n()$pt })
  output$lang_waterfall_title <- renderText({ i18n()$wf_title })
  output$footer_text <- renderText({ i18n()$footer })
  output$lang_insight <- renderUI({ markdown(i18n()$insight) })
  output$lang_hist_title <- renderText({ i18n()$hist_title })
  output$lang_ai_title <- renderText({ i18n()$ai_title })
  
  sim_input <- reactive({
    data.frame(
      Historical_Noms = input$noms,
      Historical_Wins = input$wins,
      Era = factor(input$era, levels = c("Modern Era", "Classic Era", "Golden Age"))
    )
  })
  
  prob_calc <- reactive({
    predict(model, newdata = sim_input(), type = "response")
  })
  
  output$ai_advice <- renderUI({
    dict <- i18n()
    p_val <- prob_calc()
    
    if (input$lang == "zh") {
      msg <- paste0(
        "**[ 戰略判定 ]**<br/>"
      )
      
      if (input$noms == 0) {
        msg <- paste0(msg, "🟢 **新秀紅利**<br/>無提名包袱。全新面孔有時能帶來評委新鮮感。<br/><br/>")
      } else if (input$noms > 0 && input$noms <= 5) {
        msg <- paste0(msg, "🟡 **黃金競爭區**<br/>擁有少量經驗，為評委最青睞的成熟期。<br/><br/>")
      } else {
        msg <- paste0(msg, "🔴 **資歷反噬**<br/>高達 ", input$noms, " 次提名。可能觸發『陪榜效應』。<br/><br/>")
      }
      
      msg <- paste0(msg,
                    "**[ 指標結構 ]**<br/>",
                    "- **機率**: 依賽制與戰績推算。<br/>",
                    "- **獲利**: 勝率連動票房預測。<br/>",
                    "- **串流**: IMDb與大師光環驅動。"
      )
      
    } else {
      msg <- paste0(
        "**[ Diagnosis ]**<br/>"
      )
      
      if (input$noms == 0) {
        msg <- paste0(msg, "🟢 **Rookie Advantage**<br/>No baggage. Fresh faces maintain a baseline prob.<br/><br/>")
      } else if (input$noms > 0 && input$noms <= 5) {
        msg <- paste0(msg, "🟡 **Golden Zone**<br/>Balanced experience, favored by Academy.<br/><br/>")
      } else {
        msg <- paste0(msg, "🔴 **Veteran's Curse**<br/>With ", input$noms, " noms, fatigue sets in. Prob reduced.<br/><br/>")
      }
      
      msg <- paste0(msg,
                    "**[ Metrics ]**<br/>",
                    "- **Prob**: Era & record driven.<br/>",
                    "- **ROI**: Fin. ripple effects.<br/>",
                    "- **Stream**: IMDb & halo driven."
      )
    }
    HTML(paste0("<div style='font-size: 0.85em; line-height: 1.5;'>", msg, "</div>"))
  })
  
  output$win_prob <- renderText({ percent(prob_calc(), accuracy = 0.1) })
  output$roi <- renderText({ paste0(round(1 + prob_calc() * 0.8, 1), "x") })
  output$profit <- renderText({ paste0("$", round(400 + prob_calc() * 320, 0), "M") })
  output$streaming <- renderText({ paste0(round(input$imdb * 0.8 + (input$wins * 0.5), 1), "/10") })
  
  output$density_plot <- renderPlot({
    dict <- i18n()
    
    plot_data <- historical_data %>% 
      mutate(Outcome = factor(ifelse(Is_Winner == 1, dict$lw, dict$ll), levels = c(dict$lw, dict$ll)))
    
    ggplot(plot_data, aes(x = Historical_Noms, fill = Outcome)) + 
      geom_density(alpha = 0.6, color = NA, adjust = 1.2) +
      geom_vline(xintercept = input$noms, linetype = "dashed", color = "white", linewidth = 1.2) +
      annotate("label", x = input$noms, y = 0.05, label = "Target", fill = "#D4AF37", color = "black", fontface = "bold", size = 3) +
      scale_fill_manual(values = setNames(c("#D4AF37", "#FFFFFF"), c(dict$lw, dict$ll))) +
      coord_cartesian(xlim = c(0, 25)) +
      scale_x_continuous(breaks = seq(0, 25, by = 2)) + 
      labs(x = dict$lx, y = dict$ly) +
      theme_minimal() +
      theme(
        panel.grid.major = element_line(color = "#333"),
        panel.grid.minor = element_blank(),
        axis.text = element_text(color = "#888", size = 10),
        axis.title = element_text(color = "#bbb", size = 12),
        plot.background = element_rect(fill = "#121212", color = NA),
        panel.background = element_rect(fill = "#121212", color = NA),
        legend.position = "top",
        legend.title = element_blank(),
        legend.text = element_text(color = "#E0E0E0", size = 10)
      )
  })
  
  output$waterfall_plot <- renderPlot({
    dict <- i18n()
    
    df_base <- data.frame(Historical_Noms = 0, Historical_Wins = 0, Era = factor(input$era, levels=c("Modern Era", "Classic Era", "Golden Age")))
    p_base <- predict(model, newdata = df_base, type = "response")
    
    df_noms <- data.frame(Historical_Noms = input$noms, Historical_Wins = 0, Era = factor(input$era, levels=c("Modern Era", "Classic Era", "Golden Age")))
    p_noms <- predict(model, newdata = df_noms, type = "response")
    
    p_final <- prob_calc()
    
    diff_noms <- p_noms - p_base
    diff_wins <- p_final - p_noms
    
    wf <- data.frame(
      step = factor(c(dict$wf_base, dict$wf_noms, dict$wf_wins, dict$wf_final), levels = c(dict$wf_base, dict$wf_noms, dict$wf_wins, dict$wf_final)),
      val = c(p_base, diff_noms, diff_wins, p_final),
      type = c("Base", ifelse(diff_noms >= 0, "Positive", "Negative"), ifelse(diff_wins >= 0, "Positive", "Negative"), "Final")
    )
    
    wf$end <- cumsum(c(p_base, diff_noms, diff_wins, 0))
    wf$end[4] <- p_final
    wf$start <- c(0, wf$end[1:2], 0)
    wf$id <- 1:4
    
    ggplot(wf, aes(xmin = id - 0.45, xmax = id + 0.45, ymin = start, ymax = end, fill = type)) +
      geom_rect(color = "#121212") +
      scale_fill_manual(values = c("Base" = "#888888", "Positive" = "#2ecc71", "Negative" = "#e74c3c", "Final" = "#D4AF37")) +
      scale_x_continuous(breaks = 1:4, labels = wf$step) +
      scale_y_continuous(labels = percent_format()) +
      geom_text(aes(x = id, y = pmax(start, end) + 0.02, label = percent(val, 0.1)), color = "white", size = 4, fontface = "bold") +
      labs(x = "", y = "") +
      theme_minimal() +
      theme(
        panel.grid.major.y = element_line(color = "#333"),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text.x = element_text(color = "#E0E0E0", size = 11, fontface = "bold"),
        axis.text.y = element_text(color = "#E0E0E0", size = 10),
        plot.background = element_rect(fill = "#121212", color = NA),
        panel.background = element_rect(fill = "#121212", color = NA),
        legend.position = "none"
      )
  })
  
  output$history_table <- renderDT({
    dict <- i18n()
    datatable(historical_data %>% select(Year, Film, Composer, Is_Winner, Historical_Noms, Historical_Wins, Era), 
              options = list(pageLength = 15, scrollX = TRUE, dom = 'Bfrtip'),
              rownames = FALSE,
              colnames = dict$cols
    ) %>%
      formatStyle('Is_Winner', target = 'row', backgroundColor = styleEqual(c(0, 1), c('#1E1E1E', '#3A3219')))
  })
}

shinyApp(ui, server)