outcome1_tab <- function() {
  nav_panel(
    value = "outcome1_page",
    "Family support",
    gov_main_layout(
      gov_row(
        column(
          width = 12,
          h2(
            "Outcome 1: Children, young people and families stay together and get the help they need"
          ),
        )
      ),
      gov_row(
        # Input boxes for geographic level and geographic breakdown
        div(
          class = "geo_input_box",
          style = "min-height:100%; height = 100%; overflow-y: visible",
          layout_columns(
            selectizeInput(
              inputId = "select_geography_o1",
              label = "Select a geographical level:",
              choices = unique(
                cla_rates %>%
                  filter(
                    geographic_level != "Statistical neighbours (median)"
                  ) %>%
                  pull("geographic_level")
              ),
              selected = NULL,
              multiple = FALSE,
              options = NULL
            ),
            conditionalPanel(
              condition = "input.select_geography_o1 != 'National'",
              selectizeInput(
                inputId = "geographic_breakdown_o1",
                label = "Select a location: ",
                choices = NULL,
                selected = NULL,
                multiple = FALSE,
                options = NULL
              )
            ),
            panel(),
            col_widths = c(4, 4, 4)
          ),
          # checkboxes for comparisons
          layout_columns(
            conditionalPanel(
              condition = "input.select_geography_o1 != 'National'",
              column(
                width = 12,
                checkbox_Input(
                  inputId = "national_comparison_checkbox_o1",
                  cb_labels = "Compare with national",
                  checkboxIds = "Yes_national_o1",
                  label = "",
                  hint_label = NULL,
                  small = TRUE
                )
              )
            ),
            conditionalPanel(
              condition = "(input.select_geography_o1 == 'Local authority')",
              column(
                width = 12,
                checkbox_Input(
                  inputId = "region_comparison_checkbox_o1",
                  cb_labels = "Compare with region",
                  checkboxIds = "Yes_region_o1",
                  label = "",
                  hint_label = NULL,
                  small = TRUE
                )
              )
            ),
            conditionalPanel(
              condition = "(input.select_geography_o1 == 'Local authority')",
              column(
                width = 12,
                checkbox_Input(
                  inputId = "sn_comparison_checkbox_o1",
                  cb_labels = "Compare with statistical neighbours",
                  checkboxIds = "Yes_sn_o1",
                  label = "",
                  hint_label = NULL,
                  small = TRUE
                )
              )
            ),
            col_widths = c(4, 4, 4)
          )
        )
      ),
      gov_row(
        # Confirmation of user selection
        p(
          htmlOutput("outcome1_choice_text1"),
          htmlOutput("outcome1_choice_text2")
        ),
      ),
      gov_row(
        div(
          tabsetPanel(
            id = "outcome1_panels",
            type = "tabs",
            # Domain 1: Access to support and getting help --------------
            tabPanel(
              "Access to support and getting help",
              fluidRow(
                br(),
                column(
                  width = 6,
                  value_box(
                    title = "Children in need rate per 10,000 children",
                    value = htmlOutput("cin_rate_headline_txt")
                  )
                ),
                column(
                  width = 6,
                  value_box(
                    title = "Re-referrals within 12 months of a previous referral",
                    value = htmlOutput("cin_referral_headline_txt")
                  )
                ),
              ),
              accordion(
                ### CIN ------------------
                accordion_panel(
                  "Rate of children in need (CIN)",
                  gov_row(
                    h2("Rate of children in need (CIN)"),
                    p(
                      "Helping children to stay together with their families means ensuring the right support is in place at earlier stages of intervention.
                    Looking at the flow of children who become CIN will show children being supported by the wider system. Combined with family stability indicators, this will reflect a broad view of flow into and through the children’s social care system."
                    ),
                    insert_text(
                      inputId = "CIN_definition",
                      text = paste(
                        "<b>",
                        "Rate of children in need (CIN)",
                        "</b><br>",
                        "The rate of children in need is calculated as the number of children in need at 31 March, per 10,000 children in the population."
                      )
                    ),
                    plotlyOutput("plot_cin_rate"),
                    br(),
                    details(
                      inputId = "tbl_cin_rate",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_cin_rate",
                          filename = "CIN_rates.csv"
                        ),
                        reactableOutput("table_cin_rate")
                      )))
                    ),
                    details(
                      inputId = "CIN_info",
                      label = "Additional information:",
                      help_text = tags$ul(
                        tags$li(
                          "Rate of children as at 31 March 2026 assessed as needing help and protection as a result of risks to their development or health."
                        ),
                        tags$li(
                          "Rates per 10,000 children are calculated based on ",
                          a(
                            href = "https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/populationestimates/datasets/populationestimatesforukenglandandwalesscotlandandnorthernireland",
                            "ONS mid-year population estimates (opens in a new tab)",
                            target = "_blank"
                          ),
                          "for children aged 0 to 17 years. ",
                          a(
                            href = "https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/populationestimates/bulletins/populationestimatesforenglandandwales/mid2024#revisions-to-population-data",
                            "Revised population estimates (opens in new tab)",
                            target = "_blank"
                          ),
                          " for 2022 and 2024, to incorporate improved international and internal migration data, were used to calculate revised rates for 2023 and 2025 in this publication. The rates for each year were calculated based on population estimates for the preceding year. For example, population estimates for 2025 were used to calculate 2026 rates."
                        ),
                        tags$li(
                          "The impact of these revisions at a national level has resulted in changes to the following rates, per 10,000 children:",
                          tags$ul(
                            tags$li(
                              "For children in need, an increase of 1.4 in 2023 (from 338.7 to 340.1), an increase of 2.9 in 2024 (from 331.2 to 334.1), and an increase of 4.3 in 2025 (from 330.3 to 334.6)."
                            ),
                            tags$li(
                              "For children on child protection plans, an increase of 0.1 in 2023 (from 42.7 to 42.8), an increase of 0.3 in 2024 (from 41.4 to 41.7), and an increase of 0.5 in 2025 (from 40.6 to 41.1)."
                            )
                          )
                        ),
                        tags$li(
                          "Data for the years ending 31 March 2021 and 2022 is not available for Hackney local authority, therefore 2020 data for Hackney has been included in the 2021 and 2022 national totals and regional totals. Data for the year ending 31 March 2024 is not available for Hampshire local authority, therefore 2023 data for Hampshire has been included in the 2024 national and regional totals. Refer to the methodology page for more information."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, please refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/characteristics-of-children-in-need/data-guidance",
                            "Children in need data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, please refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/characteristics-of-children-in-need-methodology",
                            "Children in need methodology.",
                            target = "_blank"
                          )
                        )
                      )
                    ),
                  ),
                  # cin by region
                  gov_row(
                    h2("CIN rates by region"),
                    p(
                      "This is a static chart and will not react to geographical level and location selected in the filters at the top."
                    ),
                    br(),
                    plotlyOutput("plot_cin_rate_reg"),
                    br(),
                    br(),
                    details(
                      inputId = "tbl_cin_rates_reg",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_cin_rates_reg",
                          filename = "CIN_rates_regions.csv"
                        ),
                        reactableOutput("table_cin_rates_reg")
                      )))
                    ),
                    details(
                      inputId = "CIN_reg_info",
                      label = "Additional information:",
                      help_text = tags$ul(
                        tags$li(
                          "Rate of children as at 31 March 2026 assessed as needing help and protection as a result of risks to their development or health."
                        ),
                        tags$li(
                          "Rates per 10,000 children are calculated based on ",
                          a(
                            href = "https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/populationestimates/datasets/populationestimatesforukenglandandwalesscotlandandnorthernireland",
                            "ONS mid-year population estimates (opens in a new tab)",
                            target = "_blank"
                          ),
                          "for children aged 0 to 17 years. ",
                          a(
                            href = "https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/populationestimates/bulletins/populationestimatesforenglandandwales/mid2024#revisions-to-population-data",
                            "Revised population estimates (opens in new tab)",
                            target = "_blank"
                          ),
                          " for 2022 and 2024, to incorporate improved international and internal migration data, were used to calculate revised rates for 2023 and 2025 in this publication. The rates for each year were calculated based on population estimates for the preceding year. For example, population estimates for 2025 were used to calculate 2026 rates."
                        ),
                        tags$li(
                          "The impact of these revisions at a national level has resulted in changes to the following rates, per 10,000 children:",
                          tags$ul(
                            tags$li(
                              "For children in need, an increase of 1.4 in 2023 (from 338.7 to 340.1), an increase of 2.9 in 2024 (from 331.2 to 334.1), and an increase of 4.3 in 2025 (from 330.3 to 334.6)."
                            ),
                            tags$li(
                              "For children on child protection plans, an increase of 0.1 in 2023 (from 42.7 to 42.8), an increase of 0.3 in 2024 (from 41.4 to 41.7), and an increase of 0.5 in 2025 (from 40.6 to 41.1)."
                            )
                          )
                        ),
                        tags$li(
                          "Data for the years ending 31 March 2021 and 2022 is not available for Hackney local authority, therefore 2020 data for Hackney has been included in the 2021 and 2022 national totals and regional totals. Data for the year ending 31 March 2024 is not available for Hampshire local authority, therefore 2023 data for Hampshire has been included in the 2024 national and regional totals. Refer to the methodology page for more information."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, please refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/characteristics-of-children-in-need/data-guidance",
                            "Children in need data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, please refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/characteristics-of-children-in-need-methodology",
                            "Children in need methodology.",
                            target = "_blank"
                          )
                        )
                      )
                    ),
                  ),
                  # cin by local authority
                  gov_row(
                    h2("CIN rates by local authority"),
                    p(sprintf(
                      "The charts below represent data from %s.",
                      max(cin_rates$time_period)
                    )),
                    radioGroupButtons(
                      "cin_stats_toggle",
                      label = NULL,
                      choices = c(
                        "All local authorities",
                        "10 statistical neighbours"
                      ),
                      selected = "All local authorities",
                      justified = TRUE
                    ),
                    uiOutput("SN_cin"),
                  )
                ),
                ### Repeat referrals --------------
                accordion_panel(
                  "Repeat referrals (within 12 months)",
                  gov_row(
                    h2("Repeat referrals (within 12 months)"),
                    p(
                      "If children are being referred to services repeatedly, this suggests that they and their families may not be receiving
                   the support necessary to allow them to thrive  independently as a family unit. Multiple referrals can be inefficient and
                   cause additional upset and trauma for the child and family, therefore reducing the rate of repeat referrals will result in better outcomes."
                    ),
                    insert_text(
                      inputId = "CIN_referrals_definition",
                      text = paste(
                        "<b>",
                        "Re-referrals within 12 months",
                        "</b><br>",
                        "Percentage of referrals within 12 months of a previous referral in the year to 31 March."
                      )
                    ),
                    plotlyOutput("plot_cin_referral"),
                    br(),
                    br(),
                    details(
                      inputId = "tbl_cin_referral",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_cin_referral",
                          filename = "CIN_re_referral_rates.csv"
                        ),
                        reactableOutput("table_cin_referral")
                      )))
                    ),
                    details(
                      inputId = "CIN_referral_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Data for the years ending 31 March 2021 and 2022 is not available for Hackney local authority, therefore 2020 data for Hackney has been included in the 2021 and 2022 national totals and regional totals. Data for the year ending 31 March 2024 is not available for Hampshire local authority, therefore 2023 data for Hampshire has been included in the 2024 national and regional totals. Refer to the methodology page for more information."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, please refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/characteristics-of-children-in-need/data-guidance",
                            "Children in need data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, please refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/characteristics-of-children-in-need-methodology",
                            "Children in need methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    ),
                  ),
                  # re-referrals by region
                  gov_row(
                    h2("Re-referrals by region"),
                    p(
                      "This is a static chart and will not react to geographical level and location selected in the filters at the top."
                    ),
                    br(),
                    plotlyOutput("plot_cin_referral_reg"),
                    br(),
                    br(),
                    details(
                      inputId = "tbl_cin_referral_reg",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_cin_referral_reg",
                          filename = "CIN_re_referral_rates_regions.csv"
                        ),
                        reactableOutput("table_cin_referral_reg")
                      )))
                    ),
                    details(
                      inputId = "CIN_referral_reg_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Data for the years ending 31 March 2021 and 2022 is not available for Hackney local authority, therefore 2020 data for Hackney has been included in the 2021 and 2022 national totals and regional totals. Data for the year ending 31 March 2024 is not available for Hampshire local authority, therefore 2023 data for Hampshire has been included in the 2024 national and regional totals. Refer to the methodology page for more information."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, please refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/characteristics-of-children-in-need/data-guidance",
                            "Children in need data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, please refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/characteristics-of-children-in-need-methodology",
                            "Children in need methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    ),
                  ),
                  # re-referrals by local authority
                  gov_row(
                    h2("Re-referrals by local authority"),
                    p(sprintf(
                      "The charts below represent data from %s.",
                      max(cin_referrals$time_period)
                    )),
                    radioGroupButtons(
                      "cin_referral_stats_toggle",
                      label = NULL,
                      choices = c(
                        "All local authorities",
                        "10 statistical neighbours"
                      ),
                      selected = "All local authorities",
                      justified = TRUE
                    ),
                    uiOutput("SN_cin_referral"),
                  )
                ),
                open = FALSE
              ),
            ),
            # Domain 2: Family stability --------------
            tabPanel(
              "Family stability",
              # Headline stats boxes
              fluidRow(
                column(
                  width = 6,
                  value_box(
                    title = "Rate of children starting to be looked after, per 10,000 children",
                    value = htmlOutput("cla_rate_headline_txt")
                  )
                ),
                column(
                  width = 6,
                  value_box(
                    title = "Rate of children looked after at 31 March, per 10,000 children",
                    value = htmlOutput("cla_march_rate_headline_txt")
                  )
                ),
                br(),
              ),
              fluidRow(
                column(
                  width = 6,
                  value_box(
                    title = "Rate of children starting to be looked after who were UASC, per 10,000 children",
                    value = htmlOutput("uasc_rate_headline_txt")
                  )
                ),
                column(
                  width = 6,
                  value_box(
                    title = "Rate of children looked after at 31 March who were UASC, per 10,000 children",
                    value = htmlOutput("uasc_31_march_rate_headline_txt")
                  )
                ),
                br(),
              ),
              # Accordion for indicators
              accordion(
                ## CLA rate ------------
                accordion_panel(
                  "Children starting to be looked after each year",
                  gov_row(
                    h2("Children starting to be looked after each year"),
                    p(
                      "This measures the flow of those children moving into care."
                    ),
                    insert_text(
                      inputId = "cla_rate_definition",
                      text = paste(
                        "<b>",
                        "Rate of children who started to be looked after",
                        "</b><br>",
                        "The children starting to be looked after rate is calculated as the number of children starting to be looked after each year, per 10,000 children in the population."
                      )
                    ),
                    plotlyOutput("plot_cla_rate"),
                    br(),
                    details(
                      inputId = "tbl_cla_rate",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_cla_rate",
                          filename = "cla_rates.csv"
                        ),
                        reactableOutput("table_cla_rate")
                      )))
                    ),
                    details(
                      inputId = "cla_rate_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Only the first occasion on which a child started to be looked after in the local authority during year has been counted. The care of a small number of children each year is transferred between LAs, in national figures these children will be counted as starting once within each LA. For more information see the methodology document (link below)."
                        ),
                        tags$li(
                          "Figures exclude children looked after under a series of short-term placements."
                        ),
                        tags$li(
                          "Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to view the equivalent data in earlier releases of the publication."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "children looked after data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                            "children looked after methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    )
                  ),
                  # CLA rate region
                  gov_row(
                    h2(
                      "Rate of children starting to be looked after by region"
                    ),
                    p(
                      "This is a static chart and will not react to geographical level and location selected in the filters at the top."
                    ),
                    br(),
                    plotlyOutput("plot_cla_rate_reg"),
                    br(),
                    details(
                      inputId = "tbl_cla_rate_reg",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_cla_rate_reg",
                          filename = "cla_rates_regions.csv"
                        ),
                        reactableOutput("table_cla_rate_reg")
                      )))
                    ),
                    details(
                      inputId = "cla_rate_reg_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Only the first occasion on which a child started to be looked after in the local authority during year has been counted. The care of a small number of children each year is transferred between LAs, in national figures these children will be counted as starting once within each LA. For more information see the methodology document (link below)."
                        ),
                        tags$li(
                          "Figures exclude children looked after under a series of short-term placements."
                        ),
                        tags$li(
                          "Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to view the equivalent data in earlier releases of the publication."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "children looked after data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                            "children looked after methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    )
                  ),
                  ## cla rate by local authority
                  gov_row(
                    h2(
                      "Rate of children starting to be looked after by local authority"
                    ),
                    p(sprintf(
                      "The charts below represent data from %s.",
                      max(cla_rates$time_period)
                    )),
                    radioGroupButtons(
                      "cla_stats_toggle",
                      label = NULL,
                      choices = c(
                        "All local authorities",
                        "10 statistical neighbours"
                      ),
                      selected = "All local authorities",
                      justified = TRUE
                    ),
                    uiOutput("SN_cla"),
                  )
                ),
                ## CLA at 31 March ---------
                accordion_panel(
                  "Rate of children looked after at 31 March",
                  gov_row(
                    h2("Rate of children looked after at 31 March"),
                    p(
                      "This metric measures the rate of children in care as a proportion of the 0-17 population. Avoiding permanent placements in care is a good indicator of supporting families to remain together"
                    ),
                    insert_text(
                      inputId = "cla_31_March_rate_definition",
                      text = paste(
                        "<b>",
                        "Rate of children looked after at 31 March",
                        "</b><br>",
                        "The children looked after rate is calculated as the number of children looked after at 31 March, per 10,000 children in the population."
                      )
                    ),
                    br(),
                    plotlyOutput("plot_cla_rate_march"),
                    br(),
                    br(),
                    details(
                      inputId = "tbl_cla_rate_march",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_cla_rate_march",
                          filename = "cla_march_rates.csv"
                        ),
                        reactableOutput("table_cla_rate_march")
                      )))
                    ),
                    details(
                      inputId = "cla_rate_march_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to view the equivalent data in earlier releases of the publication."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "children looked after data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                            "children looked after methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    )
                  ),
                  # cla on 31 march by region
                  gov_row(
                    h2("Rate of children looked after at 31 March by region"),
                    p(
                      "This is a static chart and will not react to geographical level and location selected in the filters at the top."
                    ),
                    br(),
                    plotlyOutput("plot_cla_march_reg"),
                    br(),
                    br(),
                    details(
                      inputId = "tbl_cla_march_reg",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_cla_march_reg",
                          filename = "cla_march_rates_regions.csv"
                        ),
                        reactableOutput("table_cla_march_reg")
                      )))
                    ),
                    details(
                      inputId = "cla_rate_march_reg_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to view the equivalent data in earlier releases of the publication."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "children looked after data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                            "children looked after methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    )
                  ),
                  # cla on 31 march by local authority
                  gov_row(
                    h2(
                      "Rate of children looked after at 31 March by local authority"
                    ),
                    p(sprintf(
                      "The charts below represent data from %s.",
                      max(cla_rates$time_period)
                    )),
                    br(),
                    radioGroupButtons(
                      "cla_march_stats_toggle",
                      label = NULL,
                      choices = c(
                        "All local authorities",
                        "10 statistical neighbours"
                      ),
                      selected = "All local authorities",
                      justified = TRUE
                    ),
                    uiOutput("SN_cla_march"),
                  )
                ),
                ## CLA UASC -------------
                accordion_panel(
                  "Children starting to be looked after each year, with a breakdown by whether they are Unaccompanied Asylum Seeking Children (UASC)",
                  gov_row(
                    h2(
                      "Rate of children starting to be looked after who were Unaccompanied Asylum Seeking Children"
                    ),
                    p(
                      "This measures the flow of those children moving into care who are UASC. UASC are children, who have applied for asylum in their own right and are separated from both parents and/or any other responsible adult. Local authorities have a legal duty to provide accommodation for these children. This breakdown is provided for context."
                    ),
                    insert_text(
                      inputId = "cla_rate__starting_definition",
                      text = paste(
                        "<b>",
                        "Rate of children who started to be looked after",
                        "</b><br>",
                        "The children starting to be looked after rate is calculated as the number of children starting to be looked after each year, per 10,000 children in the population."
                      )
                    ),
                    br(),
                    plotlyOutput("plot_uasc"),
                    br(),
                    br(),
                    details(
                      inputId = "tbl_uasc",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_uasc",
                          filename = "cla_UASC_rates.csv"
                        ),
                        reactableOutput("table_uasc")
                      )))
                    ),
                    details(
                      inputId = "cla_UASC_rate_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Rates are calculated using published number of children starting to be looked after each year, who are UASC and non-UASC, which have been rounded to the nearest 10 at national and regional level (unrounded for local authority figures)."
                        ),
                        tags$li(
                          "Only the first occasion on which a child started to be looked after in the local authority during year has been counted. The care of a small number of children each year is transferred between LAs, in national figures these children will be counted as starting once within each LA. For more information see the methodology document (link below)."
                        ),
                        tags$li(
                          "Following the introduction of the National Transfer Scheme (NTS) in 2016, there has been an agreement between local authorities to transfer UASC to ensure a more equitable distribution of UASC across all local authorities. This means that some UASC will be counted more than once in the national and regional CLA starting figures if they started to be looked after within more than 1 local
                                  authority during the year. In 2019 we estimate that nationally, the number of UASC starts was overestimated by 9%, this increased to 15% in 2023 following the mandation of the NTS in February 2022."
                        ),
                        tags$li(
                          "Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to view the equivalent data in earlier releases of the publication."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "children looked after data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                            "children looked after methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    )
                  ),
                  ## CLA UASC region
                  gov_row(
                    h2(
                      "Rate of children starting to be looked after by region who were Unaccompanied Asylum Seeking Children"
                    ),
                    p(
                      "This is a static chart and will not react to geographical level and location selected in the filters at the top."
                    ),
                    p(sprintf(
                      "The chart represents data from %s.",
                      max(combined_cla_data$time_period)
                    )),
                    br(),
                    plotlyOutput("plot_uasc_reg"),
                    br(),
                    br(),
                    details(
                      inputId = "tbl_uasc_reg",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_uasc_reg",
                          filename = "cla_UASC_rates_regions.csv"
                        ),
                        reactableOutput("table_uasc_reg")
                      )))
                    ),
                    details(
                      inputId = "cla_UASC_rate_reg_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Rates are calculated using published number of children starting to be looked after each year, who are UASC and non-UASC, which have been rounded to the nearest 10 at national and regional level (unrounded for local authority figures)."
                        ),
                        tags$li(
                          "Only the first occasion on which a child started to be looked after in the local authority during year has been counted. The care of a small number of children each year is transferred between LAs, in national figures these children will be counted as starting once within each LA. For more information see the methodology document (link below)."
                        ),
                        tags$li(
                          "Following the introduction of the National Transfer Scheme (NTS) in 2016, there has been an agreement between local authorities to transfer UASC to ensure a more equitable distribution of UASC across all local authorities. This means that some UASC will be counted more than once in the national and regional CLA starting figures if they started to be looked after within more than 1 local
                                  authority during the year. In 2019 we estimate that nationally, the number of UASC starts was overestimated by 9%, this increased to 15% in 2023 following the mandation of the NTS in February 2022."
                        ),
                        tags$li(
                          "Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to view the equivalent data in earlier releases of the publication."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "children looked after data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                            "children looked after methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    )
                  ),
                  ## CLA UASC by local authority
                  gov_row(
                    h2(
                      "Rate of children starting to be looked after by local authority who were Unaccompanied Asylum Seeking Children"
                    ),
                    p(sprintf(
                      "The charts below represent data from %s.",
                      max(combined_cla_data$time_period)
                    )),
                    radioGroupButtons(
                      "uasc_stats_toggle",
                      label = NULL,
                      choices = c(
                        "All local authorities",
                        "10 statistical neighbours"
                      ),
                      selected = "All local authorities",
                      justified = TRUE
                    ),
                    uiOutput("SN_uasc"),
                  )
                ),
                ## CLA UASC 31 March -------------
                accordion_panel(
                  "Children looked after each year at 31 March, with a breakdown by whether they are Unaccompanied Asylum Seeking Children (UASC)",
                  gov_row(
                    h2(
                      "Rate of children looked after at the 31st March who were Unaccompanied Asylum Seeking Children"
                    ),
                    p(
                      "This measures the stock number in care who are UASC. UASC are children, who have applied for asylum in their own right and are separated from both parents and/or any other responsible adult. Local authorities have a legal duty to provide accommodation for these children. This breakdown is provided for context."
                    ),
                    insert_text(
                      inputId = "cla_rate_31_march_definition",
                      text = paste(
                        "<b>",
                        "Rate of children looked after at the 31st March",
                        "</b><br>",
                        "The children looked after rate is calculated as the number of children looked after at 31 March, per 10,000 children in the population."
                      )
                    ),
                    br(),
                    plotlyOutput("plot_uasc_31_march"),
                    br(),
                    br(),
                    details(
                      inputId = "tbl_uasc_31_march",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_uasc_31_march",
                          filename = "cla_UASC_rates_31_march.csv"
                        ),
                        reactableOutput("table_uasc_31_march")
                      )))
                    ),
                    details(
                      inputId = "cla_UASC_31_march_rate_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Rates are calculated using published number of children looked after at the 31st March each year, who are UASC and non-UASC, which have been rounded to the nearest 10 at national and regional level (unrounded for local authority figures)."
                        ),
                        tags$li(
                          "Only the first occasion on which a child started to be looked after in the local authority during year has been counted. The care of a small number of children each year is transferred between LAs, in national figures these children will be counted as starting once within each LA. For more information see the methodology document (link below)."
                        ),
                        tags$li(
                          "Following the introduction of the National Transfer Scheme (NTS) in 2016, there has been an agreement between local authorities to transfer UASC to ensure a more equitable distribution of UASC across all local authorities. This means that some UASC will be counted more than once in the national and regional CLA starting figures if they started to be looked after within more than 1 local
                                  authority during the year. In 2019 we estimate that nationally, the number of UASC starts was overestimated by 9%, this increased to 15% in 2023 following the mandation of the NTS in February 2022."
                        ),
                        tags$li(
                          "Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to view the equivalent data in earlier releases of the publication."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "children looked after data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                            "children looked after methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    )
                  ),
                  ## CLA UASC region
                  gov_row(
                    h2(
                      "Rate of children looked after at 31st March by region who were Unaccompanied Asylum Seeking Children"
                    ),
                    p(
                      "This is a static chart and will not react to geographical level and location selected in the filters at the top."
                    ),
                    p(sprintf(
                      "The chart represents data from %s.",
                      max(combined_cla_data$time_period)
                    )),
                    br(),
                    plotlyOutput("plot_uasc_31_march_reg"),
                    br(),
                    br(),
                    details(
                      inputId = "tbl_uasc_31_march_reg",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "table_uasc_31_march_reg",
                          filename = "cla_UASC_31_march_rates_regions.csv"
                        ),
                        reactableOutput("table_uasc_31_march_reg")
                      )))
                    ),
                    details(
                      inputId = "cla_UASC_31_march_rate_reg_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Rates are calculated using published number of children starting to be looked after each year, who are UASC and non-UASC, which have been rounded to the nearest 10 at national and regional level (unrounded for local authority figures)."
                        ),
                        tags$li(
                          "Only the first occasion on which a child started to be looked after in the local authority during year has been counted. The care of a small number of children each year is transferred between LAs, in national figures these children will be counted as starting once within each LA. For more information see the methodology document (link below)."
                        ),
                        tags$li(
                          "Following the introduction of the National Transfer Scheme (NTS) in 2016, there has been an agreement between local authorities to transfer UASC to ensure a more equitable distribution of UASC across all local authorities. This means that some UASC will be counted more than once in the national and regional CLA starting figures if they started to be looked after within more than 1 local
                                  authority during the year. In 2019 we estimate that nationally, the number of UASC starts was overestimated by 9%, this increased to 15% in 2023 following the mandation of the NTS in February 2022."
                        ),
                        tags$li(
                          "Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to view the equivalent data in earlier releases of the publication."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "children looked after data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                            "children looked after methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    )
                  ),
                  ## CLA UASC 31st March by local authority
                  gov_row(
                    h2(
                      "Rate of children looked after at 31st March by local authority who were Unaccompanied Asylum Seeking Children"
                    ),
                    p(sprintf(
                      "The charts below represent data from %s.",
                      max(combined_cla_data$time_period)
                    )),
                    radioGroupButtons(
                      "uasc_31_march_stats_toggle",
                      label = NULL,
                      choices = c(
                        "All local authorities",
                        "10 statistical neighbours"
                      ),
                      selected = "All local authorities",
                      justified = TRUE
                    ),
                    uiOutput("SN_uasc_31_march"),
                  )
                ),
                open = FALSE
              )
            ),
            # Domain 3: School Stability (new domain) ----
            tabPanel(
              "School stability",
              fluidRow(
                column(
                  width = 4,
                  value_box(
                    title = "Percentage of CLA with at least one mid-year school move",
                    value = htmlOutput("school_stability_txt")
                  )
                ),
                br(),
              ),
              gov_row(
                ### School Stability -----
                accordion(
                  accordion_panel(
                    "School stability",
                    gov_row(
                      h2("School stability"),
                      p(
                        "Stable school arrangements help children maintain supportive relationships, sustain their learning, and promote their wellbeing, with any necessary school moves carefully planned and in their best interests."
                      ),
                      insert_text(
                        inputId = "school_stability_definition",
                        text = "High school instability is defined as a looked after child experiencing at least one mid-year school move during the year ending 31 March - a move at any point in the year excluding the period 1 August to 30 September."
                      ),
                      # here is the call to the module to display timeseries chart, table and download button
                      timeseries_section_ui("school_stability")
                    ),
                    gov_row(
                      h2("School stability by region"),
                      br(),
                      # here is the call the  regional barchart ui
                      regional_barchart_section_ui("school_stability")
                    ),
                    gov_row(
                      h2("School stability by local authority"),
                      br(),
                      # this is th code to display the ui module for LA/SN section
                      la_and_sn_toggle_section_ui("school_stability"),
                      br()
                    )
                  ),
                  open = FALSE
                )
              )
            ), # end of tab panel School stability

            # Domain 4: Child wellbeing and development --------------
            tabPanel(
              "Child wellbeing and development",
              fluidRow(
                column(
                  width = 4,
                  value_box(
                    title = "Overall absence for CINO at 31 March",
                    value = htmlOutput("absence_CIN_headline_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "Overall absence for CPPO at 31 March",
                    value = htmlOutput("absence_CPP_headline_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "Overall absence for CLA 12 months at 31 March",
                    value = htmlOutput("absence_CLA_headline_txt")
                  )
                ),
                br(),
              ),
              fluidRow(
                column(
                  width = 4,
                  value_box(
                    title = "Persistent absentees for CINO at 31 March (overall absence 10% or more)",
                    value = htmlOutput("persistent_CIN_headline_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "Persistent absentees for CPPO at 31 March (overall absence 10% or more)",
                    value = htmlOutput("persistent_CPP_headline_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "Persistent absentees for CLA 12 months at 31 March (overall absence 10% or more)",
                    value = htmlOutput("persistent_CLA_headline_txt")
                  )
                ),
                br(),
              ),
              fluidRow(
                column(
                  width = 4,
                  value_box(
                    title = "Severe absentees for CINO at 31 March (overall absence 50% or more)",
                    value = htmlOutput("severe_CIN_headline_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "Severe absentees for CPPO at 31 March (overall absence 50% or more)",
                    value = htmlOutput("severe_CPP_headline_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "Severe absentees for CLA 12 months at 31 March (overall absence 50% or more)",
                    value = htmlOutput("severe_CLA_headline_txt")
                  )
                ),
                br(),
              ),
              gov_row(
                div(
                  class = "input_box",
                  style = "min-height:100%; height = 100%; overflow-y: visible",
                  p(
                    "This domain contains breakdowns of data for the following social care groups: children in need, excluding children on a child protection plan and children looked after (CINO), children on a child protection plan, excluding children looked after (CPPO), children looked after (CLA) for 12 months."
                  ),
                  p(
                    "It also breakdowns the data by school type: total, primary, secondary (the headline boxes above show data for 'total' school type)."
                  ),
                  p(
                    "Use the dropdowns to select which social care group and school type you would like to see in the below accordions:"
                  ),
                  selectizeInput(
                    inputId = "wellbeing_extra_breakdown",
                    label = "Select a social care group:",
                    choices = c(
                      "CINO at 31 March",
                      "CPPO at 31 March",
                      "CLA 12 months at 31 March"
                    ),
                    selected = NULL,
                    multiple = FALSE,
                    options = NULL
                  ),
                  selectizeInput(
                    inputId = "wellbeing_school_breakdown",
                    label = "Select a school type:",
                    choices = c(
                      "Total",
                      "State-funded primary",
                      "State-funded secondary"
                    ),
                    selected = NULL,
                    multiple = FALSE,
                    options = NULL
                  ),
                  details(
                    inputId = "social_definitions_info",
                    label = "Social care group definitions:",
                    help_text = (tags$ul(
                      tags$li(
                        "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                      ),
                      tags$li(
                        "CPPO refers to children on a child protection plan, excluding children looked after."
                      ),
                      tags$li(
                        "CLA 12 months refers to children looked after for 12 months (excludes children who are in respite care in their most recent episode during the reporting year)."
                      ),
                      tags$br(),
                      p(
                        "For more information on the data and definitions, refer to the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                          "Outcomes for children in need, including children looked after data guidance.",
                          target = "_blank"
                        ),
                        tags$br(),
                        "For more information on the methodology, refer to the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                          "Outcomes for children in need, including children looked after methodology.",
                          target = "_blank"
                        )
                      )
                    ))
                  ),
                  details(
                    inputId = "school_definitions_info",
                    label = "School type information:",
                    help_text = (tags$ul(
                      tags$li(
                        "Total school type includes state-funded primary and secondary schools as well as special schools and state-funded alternative provision schools."
                      ),
                      tags$li(
                        "Breakdowns for special schools and state-funded alternative provision schools are not available on the dashboard due to high levels of suppression in the published local authority level data.
                                You can view data for all breakdowns via the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england",
                          "Outcomes publication.",
                          target = "_blank"
                        ),
                      ),
                      tags$br(),
                      p(
                        "For more information on the data and definitions, refer to the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                          "Outcomes for children in need, including children looked after data guidance.",
                          target = "_blank"
                        ),
                        tags$br(),
                        "For more information on the methodology, refer to the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                          "Outcomes for children in need, including children looked after methodology.",
                          target = "_blank"
                        )
                      )
                    ))
                  ),
                  ### absence -----
                  accordion(
                    accordion_panel(
                      "School attendance",
                      gov_row(
                        h2(
                          "School attendance of children in need and children looked after"
                        ),
                        p(
                          "Attending an education setting is a key component of long term development and wellbeing for
                      children and young people, which affects their outcomes. Barriers to attendance can be prevalent
                      amongst children in need, and children’s social care has an important role in helping to overcome
                      those barriers."
                        ),
                        insert_text(
                          inputId = "Absence_definition",
                          text = paste(
                            "<b>",
                            "Absence rate",
                            "</b><br>",
                            htmlOutput("outcome1_choice_social_care_group_text")
                          )
                        ),
                        plotlyOutput("absence_time_series"),
                        br(),
                        details(
                          inputId = "table_absence",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "table_absence_rate",
                              filename = "absence_rates.csv"
                            ),
                            reactableOutput("table_absence_rate")
                          )))
                        ),
                        details(
                          inputId = "Attendance_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "Overall absence is the aggregated total of all authorised and unauthorised absences. Authorised absence is absence with permission from a teacher or other authorised school representative - including absences where a satisfactory explanation has been provided. For example, through illness.
                                Unauthorised absence is absence without permission from the school. This includes all unexplained or unjustified absences and arrivals after registration has closed. For further information see ",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/pupil-absence-in-schools-in-england#section3-1",
                                "3.1 Overall absence methodology.",
                                target = "_blank"
                              ),
                            ),
                            tags$li(
                              "Due to the disruption caused by the impact of COVID during the 2020/21 and 2021/22 academic years, caution should be taken when comparing data to previous years. No absence data relating to the full 2019/20 academic year is available."
                            ),
                            tags$li(
                              "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                            ),
                            tags$li(
                              "CPPO refers to children on a child protection plan, excluding children looked after."
                            ),
                            tags$li(
                              "CLA refers to children looked after (excludes children who are in respite care in their most recent episode during the reporting year)."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                                "Outcomes for children in need, including children looked after data guidance.",
                                target = "_blank"
                              ),
                              tags$br(),
                              "For more information on the methodology, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                                "Outcomes for children in need, including children looked after methodology.",
                                target = "_blank"
                              )
                            )
                          ))
                        ),
                      ),
                      # absence by region
                      gov_row(
                        h2("Absence rate by region"),
                        p(
                          "This chart will react to social care group selection but it will not react to geographical level and location selected in the filters at the top."
                        ),
                        br(),
                        insert_text(
                          inputId = "Absence_definition",
                          text = paste(
                            "<b>",
                            "Absence rate",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_by_region_text"
                            )
                          )
                        ),
                        plotlyOutput("plot_absence_reg"),
                        br(),
                        details(
                          inputId = "tbl_absence_reg",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "table_absence_reg",
                              filename = "absence_rates_regions.csv"
                            ),
                            reactableOutput("table_absence_reg")
                          )))
                        ),
                        details(
                          inputId = "Attendance_reg_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "Overall absence is the aggregated total of all authorised and unauthorised absences. Authorised absence is absence with permission from a teacher or other authorised school representative - including absences where a satisfactory explanation has been provided. For example, through illness.
                                Unauthorised absence is absence without permission from the school. This includes all unexplained or unjustified absences and arrivals after registration has closed. For further information see ",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/pupil-absence-in-schools-in-england#section3-1",
                                "3.1 Overall absence methodology.",
                                target = "_blank"
                              ),
                            ),
                            tags$li(
                              "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                            ),
                            tags$li(
                              "CPPO refers to children on a child protection plan, excluding children looked after."
                            ),
                            tags$li(
                              "CLA refers to children looked after (excludes children who are in respite care in their most recent episode during the reporting year)."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                                "Outcomes for children in need, including children looked after data guidance.",
                                target = "_blank"
                              ),
                              tags$br(),
                              "For more information on the methodology, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                                "Outcomes for children in need, including children looked after methodology.",
                                target = "_blank"
                              )
                            )
                          ))
                        ),
                      ),
                      # absence by local authority
                      gov_row(
                        h2("Absence rate by local authority"),
                        # p("This chart is reactive to the Local Authority and Regional filters at the top, aswell as the social care group filter, and will not react to the National filter. The chart will display all Local Authorities overall or every Local Authority in the selected Region."),
                        # p(sprintf("The charts below represent data from %s.", max(outcomes_absence$time_period))),
                        htmlOutput("outcome1_time_period_text"),
                        br(),
                        insert_text(
                          inputId = "Absence_definition",
                          text = paste(
                            "<b>",
                            "Absence rate",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_by_la_text"
                            )
                          )
                        ),
                        radioGroupButtons(
                          "absence_stats_toggle",
                          label = NULL,
                          choices = c(
                            "All local authorities",
                            "10 statistical neighbours"
                          ),
                          selected = "All local authorities",
                          justified = TRUE
                        ),
                        uiOutput("SN_absence"),
                      ),
                    ),
                    ### Persistent absence ----
                    accordion_panel(
                      "Persistent absence",
                      gov_row(
                        h2("Educational engagement: persistent absence"),
                        p(
                          "Engaging in education is a key component of long-term development and wellbeing for children and young people,
                      which affects their outcomes. Barriers to engagement can be prevalent amongst children in need,
                      and children’s social care has an important role in helping to overcome those barriers."
                        ),
                        insert_text(
                          inputId = "Persistent_absence_definition",
                          text = paste(
                            "<b>",
                            "Persistent absentees",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_text_1"
                            )
                          )
                        ),
                        plotlyOutput("persistence_time_series"),
                        br(),
                        details(
                          inputId = "table_persistence",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "table_persistent_rate",
                              filename = "persistence_absence_rates.csv"
                            ),
                            reactableOutput("table_persistent_rate")
                          )))
                        ),
                        details(
                          inputId = "Persistent_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "Persistent absence is when a pupil enrolment’s overall absence equates to 10% or more of their possible sessions. For further information see ",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/pupil-absence-in-schools-in-england#section3-2",
                                "3.2 Overall absence methodology.",
                                target = "_blank"
                              ),
                            ),
                            tags$li(
                              "Due to the disruption caused by the impact of COVID during the 2020/21 and 2021/22 academic years, caution should be taken when comparing data to previous years. No absence data relating to the full 2019/20 academic year is available."
                            ),
                            tags$li(
                              "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                            ),
                            tags$li(
                              "CPPO refers to children on a child protection plan, excluding children looked after."
                            ),
                            tags$li(
                              "CLA refers to Children Looked After (excludes children who are in respite care in their most recent episode during the reporting year)."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                                "Outcomes for children in need, including children looked after data guidance.",
                                target = "_blank"
                              ),
                              tags$br(),
                              "For more information on the methodology, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                                "Outcomes for children in need, including children looked after methodology.",
                                target = "_blank"
                              )
                            )
                          ))
                        ),
                      ),
                      ## persistent absence by region
                      gov_row(
                        h2("Persistent absence by region"),
                        p(
                          "This chart will react to social care group selection but it will not react to geographical level and location selected in the filters at the top."
                        ),
                        br(),
                        insert_text(
                          inputId = "Persistent_absence_definition",
                          text = paste(
                            "<b>",
                            "Persistent absentees",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_by_region_text_1"
                            )
                          )
                        ),
                        plotlyOutput("plot_persistent_reg"),
                        br(),
                        details(
                          inputId = "tbl_persistence_reg",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "table_persistent_reg",
                              filename = "persistence_absence_rates_regions.csv"
                            ),
                            reactableOutput("table_persistent_reg")
                          )))
                        ),
                        details(
                          inputId = "Persistent_reg_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "Persistent absence is when a pupil enrolment’s overall absence equates to 10% or more of their possible sessions. For further information see ",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/pupil-absence-in-schools-in-england#section3-2",
                                "3.2 Overall absence methodology.",
                                target = "_blank"
                              ),
                            ),
                            tags$li(
                              "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                            ),
                            tags$li(
                              "CPPO refers to children on a child protection plan, excluding children looked after."
                            ),
                            tags$li(
                              "CLA refers to Children Looked After (excludes children who are in respite care in their most recent episode during the reporting year)."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                                "Outcomes for children in need, including children looked after data guidance.",
                                target = "_blank"
                              ),
                              tags$br(),
                              "For more information on the methodology, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                                "Outcomes for children in need, including children looked after methodology.",
                                target = "_blank"
                              )
                            )
                          ))
                        ),
                      ),
                      gov_row(
                        h2("Persistent absence rate by local authority"),
                        # p("This chart is reactive to the Local Authority and Regional filters at the top, aswell as the social care group filter, and will not react to the National filter. The chart will display all Local Authorities overall or every Local Authority in the selected Region."),
                        # p(sprintf("The charts below represent data from %s.", max(outcomes_absence$time_period))),
                        htmlOutput("outcome1_time_period_text_2"),
                        br(),
                        insert_text(
                          inputId = "Persistent_absence_definition",
                          text = paste(
                            "<b>",
                            "Persistent absentees",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_by_la_text_1"
                            )
                          )
                        ),
                        radioGroupButtons(
                          "persis_abs_stats_toggle",
                          label = NULL,
                          choices = c(
                            "All local authorities",
                            "10 statistical neighbours"
                          ),
                          selected = "All local authorities",
                          justified = TRUE
                        ),
                        uiOutput("SN_persistent_abs"),
                      ),
                    ),
                    ### Severe absence accordion ----
                    accordion_panel(
                      "Severe absence",
                      gov_row(
                        h2("Educational engagement: severe absence"),
                        p(
                          "Engaging in education is a key component of long-term development and wellbeing for children and young people,
                      which affects their outcomes. Barriers to engagement can be prevalent amongst children in need,
                      and children’s social care has an important role in helping to overcome those barriers."
                        ),
                        insert_text(
                          inputId = "Severe_absence_definition",
                          text = paste(
                            "<b>",
                            "Severe absentees",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_text_severe"
                            )
                          )
                        ),
                        # here is the call to the module to display timeseries chart, table and download button
                        timeseries_section_ui("severe_absence")
                      ),
                      ## severe absence by region
                      gov_row(
                        h2("Severe absence by region"),
                        p(
                          "This chart will react to social care group selection but it will not react to geographical level and location selected in the filters at the top."
                        ),
                        br(),
                        insert_text(
                          inputId = "severe_absence_definition",
                          text = paste(
                            "<b>",
                            "Severe absentees",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_by_region_text_severe"
                            )
                          )
                        ),
                        plotlyOutput("plot_severe_reg"),
                        br(),
                        details(
                          inputId = "tbl_severe_reg",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "table_severe_reg",
                              filename = "severe_absence_rates_regions.csv"
                            ),
                            reactableOutput("table_severe_reg")
                          )))
                        ),
                        details(
                          inputId = "Severe_reg_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "A pupil is identified as severely absent if they miss 50% or more of possible sessions. For further information see ",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/pupil-absence-in-schools-in-england#section3-2",
                                "3.2 Overall absence methodology.",
                                target = "_blank"
                              ),
                            ),
                            tags$li(
                              "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                            ),
                            tags$li(
                              "CPPO refers to children on a child protection plan, excluding children looked after."
                            ),
                            tags$li(
                              "CLA refers to Children Looked After (excludes children who are in respite care in their most recent episode during the reporting year)."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                                "Outcomes for children in need, including children looked after data guidance.",
                                target = "_blank"
                              ),
                              tags$br(),
                              "For more information on the methodology, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                                "Outcomes for children in need, including children looked after methodology.",
                                target = "_blank"
                              )
                            )
                          ))
                        ),
                      ),
                      gov_row(
                        h2("Severe absence rate by local authority"),
                        # p("This chart is reactive to the Local Authority and Regional filters at the top, aswell as the social care group filter, and will not react to the National filter. The chart will display all Local Authorities overall or every Local Authority in the selected Region."),
                        # p(sprintf("The charts below represent data from %s.", max(outcomes_absence$time_period))),
                        htmlOutput("outcome1_time_period_text_severe"),
                        br(),
                        insert_text(
                          inputId = "Severe_absence_definition",
                          text = paste(
                            "<b>",
                            "Severe absentees",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_by_la_text_severe"
                            )
                          )
                        ),
                        radioGroupButtons(
                          "severe_abs_stats_toggle",
                          label = NULL,
                          choices = c(
                            "All local authorities",
                            "10 statistical neighbours"
                          ),
                          selected = "All local authorities",
                          justified = TRUE
                        ),
                        uiOutput("SN_severe_abs"),
                      ),
                    ),
                    open = FALSE
                  )
                ),
                br(),
              ),
            ),
            # Domain 5: Educational attainment ----
            tabPanel(
              "Educational attainment",
              fluidRow(
                column(
                  width = 4,
                  value_box(
                    title = "CINO at 31 March pupils achieving expected standard in reading, writing and mathematics combined (KS2)",
                    value = htmlOutput("KS2_CIN_headline_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "CPPO at 31 March pupils achieving expected standard in reading, writing and mathematics combined (KS2)",
                    value = htmlOutput("KS2_CPP_headline_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "CLA 12 months at 31 March pupils achieving expected standard in reading, writing and mathematics combined (KS2)",
                    value = htmlOutput("KS2_CLA_headline_txt")
                  )
                ),
                br(),
              ),
              fluidRow(
                column(
                  width = 4,
                  value_box(
                    title = "Average attainment 8 for CINO at 31 March (KS4)",
                    value = htmlOutput("KS4_CIN_headline_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "Average attainment 8 for CPPO at 31 March (KS4)",
                    value = htmlOutput("KS4_CPP_headline_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "Average attainment 8 for CLA 12 months at 31 March (KS4)",
                    value = htmlOutput("KS4_CLA_headline_txt")
                  )
                ),
                br(),
              ),
              gov_row(
                div(
                  class = "input_box",
                  style = "min-height:100%; height = 100%; overflow-y: visible",
                  p(
                    "This domain contains breakdowns of data for the following social care groups: children in need, excluding children on a child protection plan and children looked after (CINO), children on a child protection plan, excluding children looked after (CPPO), children looked after (CLA) for 12 months."
                  ),
                  p(
                    "Use this dropdown to select which social care group you would like to see in the below accordions:"
                  ),
                  selectizeInput(
                    inputId = "attainment_extra_breakdown",
                    label = "Select a social care group:",
                    choices = c(
                      "CINO at 31 March",
                      "CPPO at 31 March",
                      "CLA 12 months at 31 March"
                    ),
                    selected = NULL,
                    multiple = FALSE,
                    options = NULL
                  ),
                  details(
                    inputId = "social_definitions_info_2",
                    label = "Social care group definitions:",
                    help_text = (tags$ul(
                      tags$li(
                        "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                      ),
                      tags$li(
                        "CPPO refers to children on a child protection plan, excluding children looked after."
                      ),
                      tags$li(
                        "CLA refers to Children Looked After (excludes children who are in respite care in their most recent episode during the reporting year)."
                      ),
                      tags$br(),
                      p(
                        "For more information on the data and definitions, refer to the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                          "Outcomes for children in need, including children looked after data guidance.",
                          target = "_blank"
                        ),
                        tags$br(),
                        "For more information on the methodology, refer to the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                          "Outcomes for children in need, including children looked after methodology.",
                          target = "_blank"
                        )
                      )
                    ))
                  ),
                  ### ks2 attainment -----
                  accordion(
                    accordion_panel(
                      "Key stage 2 (KS2)",
                      gov_row(
                        h2("Key stage 2 attainment"),
                        p(
                          "Educational attainment is a key component of long-term development and wellbeing for children and young people, which affects their outcomes. Children should be supported to access and make progress in education to support their development and life chances. Virtual school heads have a statutory duty to promote the educational attainment of all children in their care.
                          This includes ensuring suitable and timely educational provision and managing pupil premium plus funding aligned to objectives in the child’s personal education plan"
                        ),
                        insert_text(
                          inputId = "ks2_definition",
                          text = paste(
                            "<b>",
                            "Expected standard for year 6 pupils (mostly aged 11)",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_text_2"
                            )
                          )
                        ),
                        plotlyOutput("plot_ks2_expected"),
                        br(),
                        details(
                          inputId = "table_ks2",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "table_ks2_expected",
                              filename = "ks2_attainment_rates.csv"
                            ),
                            reactableOutput("table_ks2_expected")
                          )))
                        ),
                        details(
                          inputId = "ks2_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "Data is not available for 2019/20 and 2020/21 as assessments were cancelled in these years due to the COVID-19 pandemic."
                            ),
                            tags$li(
                              "Figures for 2024/25 are based on provisional data. Figures for other years are based on final data."
                            ),
                            tags$li(
                              "Includes all state-funded, alternative provision, and non-maintained special schools with pupils eligible for assessment at Key Stage 2.
                             Participation by independent schools is voluntary, therefore includes results from independent schools that chose to submit data and met the requirements for assessment and moderation."
                            ),
                            tags$li(
                              "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                            ),
                            tags$li(
                              "CPPO refers to children on a child protection plan, excluding children looked after."
                            ),
                            tags$li(
                              "CLA refers to Children Looked After (excludes children who are in respite care in their most recent episode during the reporting year)."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                                "Outcomes for children in need, including children looked after data guidance.",
                                target = "_blank"
                              ),
                              tags$br(),
                              "For more information on the methodology, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                                "Outcomes for children in need, including children looked after methodology.",
                                target = "_blank"
                              )
                            )
                          ))
                        ),
                      ),
                      gov_row(
                        h2("KS2 attainment by region"),
                        p(
                          "This chart will react to social care group selection but it will not react to geographical level and location selected in the filters at the top."
                        ),
                        br(),
                        insert_text(
                          inputId = "ks2_definition",
                          text = paste(
                            "<b>",
                            "Expected standard for year 6 pupils (mostly aged 11)",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_by_region_text_2"
                            )
                          )
                        ),
                        plotlyOutput("plot_ks2_reg"),
                        br(),
                        details(
                          inputId = "tbl_ks2_reg",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "table_ks2_reg",
                              filename = "ks2_attainment_rates_region.csv"
                            ),
                            reactableOutput("table_ks2_reg")
                          )))
                        ),
                        details(
                          inputId = "ks2_reg_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "Figures for 2024/25 are based on provisional data."
                            ),
                            tags$li(
                              "Includes all state-funded, alternative provision, and non-maintained special schools with pupils eligible for assessment at Key Stage 2.
                             Participation by independent schools is voluntary, therefore includes results from independent schools that chose to submit data and met the requirements for assessment and moderation."
                            ),
                            tags$li(
                              "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                            ),
                            tags$li(
                              "CPPO refers to children on a child protection plan, excluding children looked after."
                            ),
                            tags$li(
                              "CLA refers to Children Looked After (excludes children who are in respite care in their most recent episode during the reporting year)."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                                "Outcomes for children in need, including children looked after data guidance.",
                                target = "_blank"
                              ),
                              tags$br(),
                              "For more information on the methodology, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                                "Outcomes for children in need, including children looked after methodology.",
                                target = "_blank"
                              )
                            )
                          ))
                        ),
                      ),
                      gov_row(
                        h2("KS2 attainment by local authority"),
                        # p("This chart is reactive to the Local Authority and Regional filters at the top, aswell as the social care group filter, and will not react to the National filter. The chart will display all Local Authorities overall or every Local Authority in the selected Region."),
                        # p(sprintf("The charts below represent data from %s.", max(outcomes_ks2$time_period))),
                        htmlOutput("outcome1_time_period_text_3"),
                        br(),
                        insert_text(
                          inputId = "ks2_definition",
                          text = paste(
                            "<b>",
                            "Expected standard for year 6 pupils (mostly aged 11)",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_by_la_text_2"
                            )
                          )
                        ),
                        radioGroupButtons(
                          "ks2_attainment_stats_toggle",
                          label = NULL,
                          choices = c(
                            "All local authorities",
                            "10 statistical neighbours"
                          ),
                          selected = "All local authorities",
                          justified = TRUE
                        ),
                        uiOutput("SN_ks2_attainment"),
                      ),
                    ),
                    ### KS4 attainment ---------
                    accordion_panel(
                      "Key stage 4 (KS4)",
                      gov_row(
                        h2("Key stage 4 attainment"),
                        p(
                          "Educational attainment is a key component of long-term development and wellbeing for children and young people, which affects their outcomes. Children should be supported to access and make progress in education to support their development and life chances.
                          Virtual school heads have a statutory duty to promote the educational attainment of all children in their care. This includes ensuring suitable and timely educational provision and managing pupil premium plus funding aligned to objectives in the child’s personal education plan."
                        ),
                        insert_text(
                          inputId = "ks4_definition",
                          text = paste(
                            "<b>",
                            "Attainment 8 for pupils finishing GCSEs (mostly aged 16)",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_text_3"
                            )
                          )
                        ),
                        plotlyOutput("plot_ks4"),
                        br(),
                        details(
                          inputId = "tbl_ks4",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "table_ks4",
                              filename = "ks4_attainment_rates.csv"
                            ),
                            reactableOutput("table_ks4")
                          )))
                        ),
                        details(
                          inputId = "ks4_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "Due to the impact of the COVID-19 pandemic, the summer examination series was cancelled in both 2020 and 2021, and alternative processes set up to award grades.
                                 The method to award grades was different in 2021 to that in 2020. The changes to the way GCSE grades were awarded in these two years means 2019/20 and 2020/21 pupil attainment data should not be
                                 directly compared to pupil attainment data from previous or later years for the purposes of measuring year on year changes in pupil performance. More detailed information on the Key Stage 4 data published within the outcomes release is available in the accompanying methodology."
                            ),
                            tags$li(
                              "Within the outcomes release comparisons are made with 2024 and with 2019. 2024 due to it being last year’s data, and to 2019 because it was the last year that summer exams were taken before the Covid-19 pandemic. Users need to exercise extreme caution when considering comparisons over time, as they may not reflect changes in pupil performance alone. More detailed information on the Key Stage 4 data published within thie outcomes release is available in the accompanying methodology."
                            ),
                            tags$li(
                              "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                            ),
                            tags$li(
                              "CPPO refers to children on a child protection plan, excluding children looked after."
                            ),
                            tags$li(
                              "CLA refers to Children Looked After (excludes children who are in respite care in their most recent episode during the reporting year)."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                                "Outcomes for children in need, including children looked after data guidance.",
                                target = "_blank"
                              ),
                              tags$br(),
                              "For more information on the methodology, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                                "Outcomes for children in need, including children looked after methodology.",
                                target = "_blank"
                              )
                            )
                          ))
                        ),
                      ),
                      gov_row(
                        h2("KS4 attainment by region"),
                        p(
                          "This chart will react to social care group selection but it will not react to geographical level and location selected in the filters at the top."
                        ),
                        br(),
                        insert_text(
                          inputId = "ks4_definition",
                          text = paste(
                            "<b>",
                            "Attainment 8 for pupils finishing GCSEs (mostly aged 16)",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_by_region_text_3"
                            )
                          )
                        ),
                        plotlyOutput("plot_ks4_reg"),
                        br(),
                        details(
                          inputId = "tbl_ks4_reg",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "table_ks4_reg",
                              filename = "ks4_attainment_rates_regions.csv"
                            ),
                            reactableOutput("table_ks4_reg")
                          )))
                        ),
                        details(
                          inputId = "ks4_reg_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "CINO refers to children in need, excluding children on a child protection plan and children looked after. This includes children on child in need plans as well as other types of plan or arrangements. It also includes children awaiting a referral to be considered, an assessment to start or, for an assessment which has started, for the assessment to be completed."
                            ),
                            tags$li(
                              "CPPO refers to children on a child protection plan, excluding children looked after."
                            ),
                            tags$li(
                              "CLA refers to Children Looked After (excludes children who are in respite care in their most recent episode during the reporting year)."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england/data-guidance",
                                "Outcomes for children in need, including children looked after data guidance.",
                                target = "_blank"
                              ),
                              tags$br(),
                              "For more information on the methodology, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/methodology/outcomes-for-children-in-need-including-children-looked-after-by-local-authorities-in-england-methodology",
                                "Outcomes for children in need, including children looked after methodology.",
                                target = "_blank"
                              )
                            )
                          ))
                        ),
                      ),
                      gov_row(
                        h2("KS4 attainment by local authority"),
                        # p("This chart is reactive to the Local Authority and Regional filters at the top, aswell as the social care group filter, and will not react to the National filter. The chart will display all Local Authorities overall or every Local Authority in the selected Region."),
                        # p(sprintf("The charts below represent data from %s.", max(outcomes_ks4$time_period))),
                        htmlOutput("outcome1_time_period_text_4"),
                        br(),
                        insert_text(
                          inputId = "ks4_definition",
                          text = paste(
                            "<b>",
                            "Attainment 8 for pupils finishing GCSEs (mostly aged 16)",
                            "</b><br>",
                            htmlOutput(
                              "outcome1_choice_social_care_group_by_la_text_3"
                            )
                          )
                        ),
                        radioGroupButtons(
                          "ks4_attainment_stats_toggle",
                          label = NULL,
                          choices = c(
                            "All local authorities",
                            "10 statistical neighbours"
                          ),
                          selected = "All local authorities",
                          justified = TRUE
                        ),
                        uiOutput("SN_ks4_attainment"),
                      ),
                    ),
                    open = FALSE
                  )
                ),
                br(),
              ),
            )
          )
        )
      )
    )
  )
}
