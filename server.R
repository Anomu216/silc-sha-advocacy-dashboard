# ==============================================================================
# server.R — Reactive Analytics, Maps, Plots & Privacy-Safe Downloads
# ==============================================================================

server <- function(input, output, session) {
  
  # ----------------------------------------------------------------------------
  # 1. DYNAMIC SUB-COUNTY CHOICES & ONE-CLICK FILTER RESET
  # ----------------------------------------------------------------------------
  avail_subcounties <- reactive({
    if (input$sel_county == "All Counties") {
      sort(unique(SPATIAL$sc_join_df$SubCounty))
    } else {
      SPATIAL$sc_join_df %>%
        filter(County == input$sel_county) %>%
        pull(SubCounty) %>%
        unique() %>%
        sort()
    }
  })
  
  observeEvent(input$sel_county, {
    subs <- avail_subcounties()
    shinyWidgets::updatePickerInput(
      session,
      inputId  = "sel_subcounties",
      choices  = subs,
      selected = subs
    )
  }, ignoreInit = TRUE)
  
  observeEvent(input$btn_reset, {
    all_subs <- sort(unique(SPATIAL$sc_join_df$SubCounty))
    avail_w  <- intersect(c("Baseline", "Midline", "Endline"), unique(ANALYTICS$sc_wave_agg$Wave))
    def_w    <- if (length(avail_w) > 0) tail(avail_w, 1) else "Endline"
    
    updateSelectInput(session, "sel_county", selected = "All Counties")
    shinyWidgets::updatePickerInput(
      session,
      inputId  = "sel_subcounties",
      choices  = all_subs,
      selected = all_subs
    )
    updateCheckboxGroupInput(session, "sel_arms", selected = c("Intervention", "Control"))
    updateSelectInput(session, "sel_wave", selected = def_w)
  })
  
  # ----------------------------------------------------------------------------
  # 2. FILTERED AGGREGATED DATASETS (Zero row-level data exists in server)
  # ----------------------------------------------------------------------------
  filter_agg <- function(df_in) {
    out <- df_in
    if (!is.null(input$sel_county) && input$sel_county != "All Counties" && "County" %in% names(out)) {
      out <- out %>% filter(tolower(County) == tolower(input$sel_county))
    }
    subs_all <- avail_subcounties()
    if (!is.null(input$sel_subcounties) && length(input$sel_subcounties) > 0 &&
        length(input$sel_subcounties) < length(subs_all) && "SubCounty" %in% names(out)) {
      out <- out %>% filter(tolower(SubCounty) %in% tolower(input$sel_subcounties))
    }
    if (!is.null(input$sel_arms) && length(input$sel_arms) > 0 &&
        length(input$sel_arms) < 2 && "Study_Arm" %in% names(out)) {
      out <- out %>% filter(tolower(Study_Arm) %in% tolower(input$sel_arms))
    }
    out
  }
  
  f_sc_all   <- reactive({ filter_agg(ANALYTICS$sc_wave_agg) })
  f_sc_wave  <- reactive({ f_sc_all() %>% filter(Wave == input$sel_wave) })
  f_grp_wave <- reactive({ filter_agg(ANALYTICS$grp_wave_agg) %>% filter(Wave == input$sel_wave) })
  f_groups   <- reactive({ filter_agg(SPATIAL$groups_df) })
  
  # ----------------------------------------------------------------------------
  # 3. TOP KPI VALUE BOXES (TAB 1)
  # ----------------------------------------------------------------------------
  output$kpi_wave_label <- renderText({ paste(input$sel_wave, "Participants") })
  
  output$kpi_n <- renderText({
    scales::comma(sum(f_sc_wave()$Participants_n, na.rm = TRUE))
  })
  output$kpi_groups   <- renderText({ as.character(nrow(f_groups())) })
  output$kpi_clusters <- renderText({ as.character(dplyr::n_distinct(f_groups()$SubCounty)) })
  
  output$kpi_enr <- renderText({
    n_tot <- sum(f_sc_wave()$Participants_n, na.rm = TRUE)
    if (n_tot == 0) return("\u2014")
    sprintf("%.1f%%", sum(f_sc_wave()$SHA_Registered_n, na.rm = TRUE) / n_tot * 100)
  })
  
  output$kpi_pay <- renderText({
    n_tot <- sum(f_sc_wave()$Participants_n, na.rm = TRUE)
    if (n_tot == 0) return("\u2014")
    sprintf("%.1f%%", sum(f_sc_wave()$Reg_and_Paid_n, na.rm = TRUE) / n_tot * 100)
  })
  
  # ----------------------------------------------------------------------------
  # 4. TAB 1 — INTERACTIVE LEAFLET MAP (3-County Default View, OpenStreetMap)
  # ----------------------------------------------------------------------------
  built_map <- reactive({
    sc_stats <- f_sc_wave() %>%
      mutate(
        enr_pct = round(SHA_Registered_n / Participants_n * 100, 1),
        pay_pct = round(Reg_and_Paid_n / Participants_n * 100, 1)
      )
    
    adm2_p <- SPATIAL$adm2_study
    if (input$sel_county != "All Counties") {
      adm2_p <- adm2_p %>% filter(County == input$sel_county)
    }
    
    sel_sc_active <- if (length(input$sel_subcounties) > 0) input$sel_subcounties else avail_subcounties()
    sel_arm_active <- if (length(input$sel_arms) > 0) input$sel_arms else c("Intervention", "Control")
    
    adm2_p <- adm2_p %>%
      left_join(sc_stats %>% select(SubCounty, Participants_n, enr_pct, pay_pct), by = "SubCounty") %>%
      mutate(
        Participants_n = tidyr::replace_na(Participants_n, 0L),
        enr_str = ifelse(is.na(enr_pct), "N/A", sprintf("%.1f%%", enr_pct)),
        pay_str = ifelse(is.na(pay_pct), "N/A", sprintf("%.1f%%", pay_pct)),
        is_sel  = (SubCounty %in% sel_sc_active) & (Study_Arm %in% sel_arm_active),
        fill_col = dplyr::case_when(
          Study_Arm == "Intervention" & is_sel ~ COL_INT_FILL,
          Study_Arm == "Control"      & is_sel ~ COL_CTL_FILL,
          TRUE                                 ~ COL_GRAY_FILL
        ),
        stroke_col = dplyr::case_when(
          Study_Arm == "Intervention" & is_sel ~ COL_INT,
          Study_Arm == "Control"      & is_sel ~ COL_CTL,
          TRUE                                 ~ "#94A3B8"
        ),
        fill_op = ifelse(is_sel & Study_Arm != "Non-Study", 0.65, 0.35),
        sc_label = sprintf(
          "<b>%s (%s)</b><br/>Arm: %s<br/>%s n: %d<br/>SHA Reg.: %s<br/>Reg. + Paid: %s",
          SubCounty, County, Study_Arm, input$sel_wave, Participants_n, enr_str, pay_str
        )
      )
    
    adm1_p <- SPATIAL$adm1_study
    if (input$sel_county != "All Counties") {
      adm1_p <- adm1_p %>% filter(County == input$sel_county)
    }
    
    gw <- f_grp_wave() %>%
      mutate(
        g_key   = tolower(trimws(SILC_Group_Raw)),
        enr_pct = ifelse(Participants_n > 0, SHA_Registered_n / Participants_n * 100, NA_real_),
        pay_pct = ifelse(Participants_n > 0, Reg_and_Paid_n / Participants_n * 100, NA_real_)
      )
    
    pts <- f_groups() %>%
      mutate(
        g_key = tolower(trimws(SILC_Group)),
        m_col = ifelse(Study_Arm == "Intervention", COL_INT, COL_CTL)
      ) %>%
      left_join(gw %>% select(g_key, n_grp = Participants_n, enr_pct, pay_pct), by = "g_key") %>%
      mutate(
        popup_html = ifelse(
          !is.na(n_grp),
          sprintf(
            "<div style='font-family:Inter,sans-serif;min-width:185px;'><b style='color:%s;'>%s</b><br/><b>County:</b> %s<br/><b>Sub-County:</b> %s<br/><b>Study Arm:</b> %s<br/><b>%s n:</b> %d<br/><b>SHA Reg.:</b> %.1f%%<br/><b>Reg. + Paid:</b> %.1f%%</div>",
            m_col, SILC_Group, County, SubCounty, Study_Arm, input$sel_wave, n_grp, enr_pct, pay_pct
          ),
          sprintf(
            "<div style='font-family:Inter,sans-serif;min-width:185px;'><b style='color:%s;'>%s</b><br/><b>County:</b> %s<br/><b>Sub-County:</b> %s<br/><b>Study Arm:</b> %s</div>",
            m_col, SILC_Group, County, SubCounty, Study_Arm
          )
        )
      )
    
    # Frame tightly to the 3-county (or selected county) bounding box on load, while allowing zoom-out
    bb        <- sf::st_bbox(adm2_p)
    ctr_lng   <- mean(c(as.numeric(bb["xmin"]), as.numeric(bb["xmax"])))
    ctr_lat   <- mean(c(as.numeric(bb["ymin"]), as.numeric(bb["ymax"])))
    init_zoom <- if (input$sel_county == "All Counties") 9 else 10
    
    leaflet(options = leafletOptions(minZoom = 5)) %>%
      addTiles(group = "OpenStreetMap") %>%
      setView(lng = ctr_lng, lat = ctr_lat, zoom = init_zoom) %>%
      fitBounds(
        lng1 = as.numeric(bb["xmin"]),
        lat1 = as.numeric(bb["ymin"]),
        lng2 = as.numeric(bb["xmax"]),
        lat2 = as.numeric(bb["ymax"]),
        options = list(padding = c(15, 15))
      ) %>%
      addPolygons(
        data = adm2_p,
        group = "Sub-Counties",
        fillColor = ~fill_col,
        color = ~stroke_col,
        weight = 1.5,
        fillOpacity = ~fill_op,
        label = ~lapply(sc_label, HTML),
        highlightOptions = highlightOptions(weight = 2.5, color = "#0F172A", bringToFront = FALSE)
      ) %>%
      addPolylines(
        data = adm1_p,
        group = "County Boundaries",
        color = "#0F172A",
        weight = 2.4,
        opacity = 0.9
      ) %>%
      addCircleMarkers(
        data = pts,
        lng = ~Longitude,
        lat = ~Latitude,
        group = "24 SILC Groups",
        radius = 6.5,
        color = "#FFFFFF",
        weight = 1.5,
        fillColor = ~m_col,
        fillOpacity = 0.95,
        label = ~paste0(SILC_Group, " (", Study_Arm, ")"),
        popup = ~popup_html
      ) %>%
      addLegend(
        position = "bottomright",
        colors = c(COL_INT, COL_CTL, "#94A3B8"),
        labels = c("Intervention", "Comparison (Control)", "Non-Study"),
        title = "Study Arm",
        opacity = 0.85
      ) %>%
      addLayersControl(
        overlayGroups = c("Sub-Counties", "County Boundaries", "24 SILC Groups"),
        options = layersControlOptions(collapsed = TRUE)
      )
  })
  
  output$study_map <- renderLeaflet({ built_map() })
  
  output$dl_map_html <- downloadHandler(
    filename = function() paste0("SILC_Study_Map_", input$sel_wave, ".html"),
    content  = function(file) {
      htmlwidgets::saveWidget(built_map(), file = file, selfcontained = TRUE)
    }
  )
  
  output$tbl_sc_map <- renderDT({
    df <- f_sc_wave() %>%
      mutate(
        `SHA Reg. (%)`    = round(SHA_Registered_n / Participants_n * 100, 1),
        `Reg. + Paid (%)` = round(Reg_and_Paid_n / Participants_n * 100, 1)
      ) %>%
      select(County, SubCounty, Arm = Study_Arm, n = Participants_n, `SHA Reg. (%)`, `Reg. + Paid (%)`) %>%
      arrange(County, Arm, SubCounty)
    
    datatable(
      df,
      rownames = FALSE,
      options = list(pageLength = 15, dom = "t", scrollY = "450px", scrollX = TRUE, paging = FALSE)
    )
  })
  
  # ----------------------------------------------------------------------------
  # 5. TAB 2 — SOCIODEMOGRAPHICS (TABLE 4.1 — AGGREGATED ONLY)
  # ----------------------------------------------------------------------------
  f_demo_cat <- reactive({
    validate(need(nrow(ANALYTICS$demo_cat_agg) > 0, "Baseline demographic summaries unavailable."))
    filter_agg(ANALYTICS$demo_cat_agg)
  })
  
  output$demo_kpi_n <- renderText({
    df_sex <- f_demo_cat() %>% filter(Variable == "Sex")
    scales::comma(sum(df_sex$n, na.rm = TRUE))
  })
  
  output$demo_kpi_age <- renderText({
    cont <- ANALYTICS$demo_cont_agg
    if (nrow(cont) == 0) return("\u2014")
    arm_key <- if (length(input$sel_arms) == 1) input$sel_arms[1] else "Overall"
    if (input$sel_county == "All Counties" && length(input$sel_subcounties) != 1) {
      row_a <- cont %>% filter(Scope == "Overall", Unit == "All Counties", Study_Arm == arm_key, Variable == "Age (years)")
    } else if (length(input$sel_subcounties) == 1) {
      row_a <- cont %>% filter(Scope == "SubCounty", tolower(Unit) == tolower(input$sel_subcounties[1]), Study_Arm == arm_key, Variable == "Age (years)")
    } else {
      row_a <- cont %>% filter(Scope == "County", tolower(Unit) == tolower(input$sel_county), Study_Arm == arm_key, Variable == "Age (years)")
    }
    if (nrow(row_a) == 0) return("\u2014")
    sprintf("%.1f (%.1f\u2013%.1f)", row_a$Median[1], row_a$Q25[1], row_a$Q75[1])
  })
  
  output$demo_kpi_female <- renderText({
    df_s <- f_demo_cat() %>% filter(Variable == "Sex")
    tot  <- sum(df_s$n, na.rm = TRUE)
    if (tot == 0) return("\u2014")
    fem  <- sum(df_s$n[df_s$Category == "Female"], na.rm = TRUE)
    sprintf("%.1f%% (%d)", fem / tot * 100, fem)
  })
  
  output$demo_kpi_rural <- renderText({
    df_r <- f_demo_cat() %>% filter(Variable == "Residence type")
    tot  <- sum(df_r$n, na.rm = TRUE)
    if (tot == 0) return("\u2014")
    rur  <- sum(df_r$n[df_r$Category == "Rural"], na.rm = TRUE)
    sprintf("%.1f%% (%d)", rur / tot * 100, rur)
  })
  
  demo_var_summary <- reactive({
    f_demo_cat() %>%
      filter(Variable == input$sel_demo_var) %>%
      group_by(Study_Arm, Category) %>%
      summarise(n = sum(n, na.rm = TRUE), .groups = "drop") %>%
      group_by(Study_Arm) %>%
      mutate(Arm_Total = sum(n), Pct = ifelse(Arm_Total > 0, n / Arm_Total * 100, 0)) %>%
      ungroup()
  })
  
  p_demo_bar <- reactive({
    df_v <- demo_var_summary()
    validate(need(nrow(df_v) > 0, "No baseline observations for the current filter."))
    make_demo_bar_plot(df_v, input$sel_demo_var)
  })
  
  output$plot_demo_bar <- renderPlotly({
    plotly_right_legend(p_demo_bar(), legend_title = "Study Arm", r = 140)
  })
  
  output$dl_demo_png <- downloadHandler(
    filename = function() paste0("Sociodemographics_", gsub("[^A-Za-z0-9]+", "_", input$sel_demo_var), "_300dpi.png"),
    content  = function(file) ggsave(file, plot = p_demo_bar(), width = 9.5, height = 5.2, dpi = 300, bg = "white")
  )
  
  output$tbl_demo_filtered <- renderDT({
    df_v <- demo_var_summary()
    validate(need(nrow(df_v) > 0, "No observations for current filter."))
    
    wide_arm <- df_v %>%
      mutate(val = sprintf("%d (%.1f%%)", n, Pct)) %>%
      select(Category, Study_Arm, val) %>%
      tidyr::pivot_wider(names_from = Study_Arm, values_from = val, values_fill = "0 (0.0%)")
    
    ov <- df_v %>%
      group_by(Category) %>%
      summarise(n_ov = sum(n), .groups = "drop") %>%
      mutate(Overall = sprintf("%d (%.1f%%)", n_ov, n_ov / sum(n_ov) * 100)) %>%
      select(Category, Overall)
    
    out_tbl <- left_join(wide_arm, ov, by = "Category")
    lvls <- DEMO_CAT_ORDER[[input$sel_demo_var]]
    if (!is.null(lvls)) {
      out_tbl <- out_tbl %>%
        mutate(.ord = match(Category, lvls)) %>%
        arrange(.ord, Category) %>%
        select(-.ord)
    }
    
    datatable(out_tbl, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE))
  })
  
  output$tbl_table41_full <- renderDT({
    datatable(
      TABLE_4_1_REF,
      rownames = FALSE,
      options = list(pageLength = 30, dom = "ft", paging = FALSE, scrollY = "420px", scrollX = TRUE)
    )
  })
  
  output$dl_table41_csv <- downloadHandler(
    filename = function() "Table_4_1_Baseline_Sociodemographics.csv",
    content  = function(file) readr::write_csv(TABLE_4_1_REF, file)
  )
  
  # ----------------------------------------------------------------------------
  # 6. TAB 3 — TRAJECTORIES & DiD PLOTS + 300 DPI PNG DOWNLOADS
  # ----------------------------------------------------------------------------
  traj_data <- reactive({
    w_ord <- intersect(c("Baseline", "Midline", "Endline"), unique(f_sc_all()$Wave))
    f_sc_all() %>%
      group_by(Wave, Study_Arm) %>%
      summarise(
        n     = sum(Participants_n, na.rm = TRUE),
        enr_n = sum(SHA_Registered_n, na.rm = TRUE),
        pay_n = sum(Reg_and_Paid_n, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        SHA_Enrollment    = ifelse(n > 0, enr_n / n * 100, NA_real_),
        Combined_Reg_Paid = ifelse(n > 0, pay_n / n * 100, NA_real_),
        Wave = factor(Wave, levels = w_ord)
      ) %>%
      arrange(Study_Arm, Wave)
  })
  
  p_traj_enr <- reactive({
    make_traj_plot(traj_data(), "SHA_Enrollment", "SHA Registration Across Waves (%)", "SHA Registered (%)", 100)
  })
  
  p_traj_pay <- reactive({
    make_traj_plot(traj_data(), "Combined_Reg_Paid", "Combined Registration & Payment (%)", "Registered & Paid (%)", 50)
  })
  
  p_did <- reactive({ make_did_plot(DID_DF) })
  output$plot_traj_enr <- renderPlotly({
    plotly_right_legend(p_traj_enr(), legend_title = "Study Arm", r = 140)
  })
  
  output$plot_traj_pay <- renderPlotly({
    plotly_right_legend(p_traj_pay(), legend_title = "Study Arm", r = 140)
  })
  
  output$plot_did <- renderPlotly({
    plotly_right_legend(p_did(), legend_title = "Effect Direction", r = 150)
  })
  
  output$dl_traj_enr_png <- downloadHandler(
    filename = function() "SHA_Registration_Trajectories_300dpi.png",
    content  = function(file) ggsave(file, plot = p_traj_enr(), width = 9, height = 5, dpi = 300, bg = "white")
  )
  
  output$dl_traj_pay_png <- downloadHandler(
    filename = function() "SHA_Combined_Payment_Trajectories_300dpi.png",
    content  = function(file) ggsave(file, plot = p_traj_pay(), width = 9, height = 5, dpi = 300, bg = "white")
  )
  
  output$dl_did_png <- downloadHandler(
    filename = function() "DiD_Wild_Bootstrap_300dpi.png",
    content  = function(file) ggsave(file, plot = p_did(), width = 9.5, height = 4.5, dpi = 300, bg = "white")
  )
  
  output$tbl_did_filtered <- renderDT({
    td <- traj_data() %>% mutate(Wave = as.character(Wave))
    has_both_w <- all(c("Baseline", "Endline") %in% td$Wave)
    has_both_a <- all(c("Intervention", "Control") %in% td$Study_Arm)
    if (!has_both_w || !has_both_a) {
      return(datatable(
        tibble(Note = "Select both Intervention and Control arms to view descriptive DiD delta."),
        rownames = FALSE, options = list(dom = "t")
      ))
    }
    
    calc_row <- function(col_nm, lbl) {
      c_bl <- td %>% filter(Study_Arm == "Control", Wave == "Baseline") %>% pull(.data[[col_nm]])
      c_el <- td %>% filter(Study_Arm == "Control", Wave == "Endline")  %>% pull(.data[[col_nm]])
      i_bl <- td %>% filter(Study_Arm == "Intervention", Wave == "Baseline") %>% pull(.data[[col_nm]])
      i_el <- td %>% filter(Study_Arm == "Intervention", Wave == "Endline")  %>% pull(.data[[col_nm]])
      tibble(
        Outcome          = lbl,
        `Control Δ (pp)` = round(c_el - c_bl, 2),
        `Interv. Δ (pp)` = round(i_el - i_bl, 2),
        `Raw DiD Δ (pp)` = round((i_el - i_bl) - (c_el - c_bl), 2)
      )
    }
    
    res_tbl <- bind_rows(
      calc_row("SHA_Enrollment", "SHA Registration"),
      calc_row("Combined_Reg_Paid", "Combined Reg. + Payment")
    )
    datatable(res_tbl, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE))
  })
  
  output$tbl_did_full <- renderDT({
    df_out <- DID_DF %>%
      transmute(
        Outcome,
        `DiD (pp)`         = DiD_pp,
        `95% Bootstrap CS` = sprintf("[%.2f, %.2f]", CI_Low, CI_High),
        `Bootstrap p`      = sprintf("%.4f", Bootstrap_p)
      )
    datatable(df_out, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE))
  })
  
  # ----------------------------------------------------------------------------
  # 7. TAB 4 — FOREST PLOT (LEFT LEGEND) & REGRESSION TABLE (BOLD SIG p-VALUES)
  # ----------------------------------------------------------------------------
  p_forest <- reactive({
    validate(need(nrow(ANALYTICS$fp_df) > 0, ANALYTICS$fp_msg))
    make_forest_plot(ANALYTICS$fp_df)
  })
  
  output$plot_forest <- renderPlotly({
    plotly_right_legend(p_forest(), legend_title = "Significance", l = 210, r = 140)
  })
  
  output$dl_forest_png <- downloadHandler(
    filename = function() "Forest_Plot_Endline_SHA_Determinants_300dpi.png",
    content  = function(file) ggsave(file, plot = p_forest(), width = 10.5, height = 7.2, dpi = 300, bg = "white")
  )
  
  output$tbl_forest <- renderDT({
    validate(need(nrow(ANALYTICS$fp_df) > 0, ANALYTICS$fp_msg))
    df_out <- ANALYTICS$fp_df %>%
      mutate(
        aPR     = round(aPR, 3),
        CI_Low  = round(CI_Low, 3),
        CI_High = round(CI_High, 3),
        p_value = round(p_value, 4)
      )
    
    datatable(
      df_out,
      rownames = FALSE,
      options = list(pageLength = 25, dom = "t", scrollX = TRUE)
    ) %>%
      DT::formatStyle(
        columns      = c("p_value", "Significant"),
        valueColumns = "p_value",
        fontWeight   = DT::styleInterval(0.049999, c("bold", "normal")),
        color        = DT::styleInterval(0.049999, c(COL_INT, "#1E293B"))
      )
  })
  
  # ----------------------------------------------------------------------------
  # 8. TAB 5 — BASELINE BALANCE LOVE PLOT & AGGREGATED SUMMARIES ONLY
  # ----------------------------------------------------------------------------
  p_love <- reactive({ make_love_plot(SMD_DF) })
  
  output$plot_love <- renderPlotly({
    plotly_right_legend(p_love(), legend_title = "Balance Status", r = 175)
  })
  
  output$dl_love_png <- downloadHandler(
    filename = function() "Baseline_Balance_Love_Plot_300dpi.png",
    content  = function(file) ggsave(file, plot = p_love(), width = 9.5, height = 5, dpi = 300, bg = "white")
  )
  
  agg_summary_df <- reactive({
    f_sc_wave() %>%
      mutate(
        SHA_Registered_Pct = round(SHA_Registered_n / Participants_n * 100, 1),
        Reg_and_Paid_Pct   = round(Reg_and_Paid_n / Participants_n * 100, 1)
      ) %>%
      select(
        County, SubCounty, Study_Arm, Wave, Participants_n,
        SHA_Registered_n, SHA_Registered_Pct, Reg_and_Paid_n, Reg_and_Paid_Pct
      ) %>%
      arrange(County, Study_Arm, SubCounty)
  })
  
  output$tbl_agg_summary <- renderDT({
    datatable(
      agg_summary_df(),
      rownames = FALSE,
      options = list(pageLength = 15, dom = "ftip", scrollX = TRUE)
    )
  })
  
  output$dl_agg_csv <- downloadHandler(
    filename = function() paste0("SILC_Aggregated_Summary_", input$sel_wave, ".csv"),
    content  = function(file) readr::write_csv(agg_summary_df(), file)
  )
}