outcome4_tab <- function() {
  nav_panel(
    value = "outcome4_page",
    "Stable homes",
    gov_main_layout(
      gov_row(
        column(
          width = 12,
          h2(
            "Outcome 4: Children in care and care leavers have stable, loving homes"
          ),
        )
      ),
      gov_row(
        div(
          class = "geo_input_box",
          style = "min-height:100%; height = 100%; overflow-y: visible",
          layout_columns(
            selectizeInput(
              inputId = "select_geography_o4",
              label = "Select a geographical level:",
              # Change this to look at the relevant dataset for outcome 4
              choices = unique(
                placement_data %>%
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
              condition = "input.select_geography_o4 != 'National'",
              selectizeInput(
                inputId = "geographic_breakdown_o4",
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
              condition = "input.select_geography_o4 != 'National'",
              column(
                width = 12,
                checkbox_Input(
                  inputId = "national_comparison_checkbox_o4",
                  cb_labels = "Compare with national",
                  checkboxIds = "Yes_national_o4",
                  label = "",
                  hint_label = NULL,
                  small = TRUE
                )
              )
            ),
            conditionalPanel(
              condition = "(input.select_geography_o4 == 'Local authority')",
              column(
                width = 12,
                checkbox_Input(
                  inputId = "region_comparison_checkbox_o4",
                  cb_labels = "Compare with region",
                  checkboxIds = "Yes_region_o4",
                  label = "",
                  hint_label = NULL,
                  small = TRUE
                )
              )
            ),
            conditionalPanel(
              condition = "(input.select_geography_o4 == 'Local authority')",
              column(
                width = 12,
                checkbox_Input(
                  inputId = "sn_comparison_checkbox_o4",
                  cb_labels = "Compare with statistical neighbours",
                  checkboxIds = "Yes_sn_o4",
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
        p(
          htmlOutput("outcome4_choice_text1"),
          htmlOutput("outcome4_choice_text2")
        ),
        # conditionalPanel(
        #   condition = "(input.geographic_breakdown_o4 == 'Cumbria')",
        #   p("Cumbria are included in the latest statistics because there is historic data available to review before Cumbria local authority was replaced with two new unitary authorities, Cumberland and Westmorland and Furness, in April 2023.")
        # ),
        div(
          tabsetPanel(
            id = "outcome4_panels",
            type = "tabs",
            # Domain 1 ----
            tabPanel(
              "Stability and quality of where a child lives",
              fluidRow(
                column(
                  width = 4,
                  value_box(
                    title = "% CLA at 31 March with 3 or more placements during the year",
                    value = htmlOutput("placement_changes_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "% CLA at 31 March placed more than 20 miles from home",
                    value = htmlOutput("placement_distance_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "Average number of months between decision that a child should be placed for adoption and matching of child and adopters",
                    value = htmlOutput("placement_order_match_txt")
                  )
                ),
              ),
              fluidRow(
                column(
                  width = 4,
                  value_box(
                    title = "% CLA at 31 March living in foster care",
                    value = htmlOutput("foster_placement_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "% living in secure homes and children's homes",
                    value = htmlOutput("secure_home_placement_txt")
                  )
                ),
                column(
                  width = 4,
                  value_box(
                    title = "% living in independent and semi-independent living arrangements/supported accommodation",
                    value = htmlOutput("residential_placement_txt"),
                  )
                ),
                br(),
              ),
              accordion(
                ## Placement changes during year -----------
                accordion_panel(
                  "Percentage of CLA with 3 or more placements during the year",
                  h2(
                    "Percentage of CLA with 3 or more placements during the year"
                  ),
                  p(
                    "Those children who cannot remain living with families or family network should be provided with a stable home environment. Minimising changes to the number of times that children have to move home while in care is key to this ambition."
                  ),
                  gov_row(
                    plotlyOutput("placement_changes_ts_plot"),
                    br(),
                    details(
                      inputId = "tbl_placement_type",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "placement_changes_tbl",
                          filename = "cla_more_than_3_placements.csv"
                        ),
                        reactableOutput("placement_changes_tbl")
                      )))
                    ),
                    details(
                      inputId = "placement_changes_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Numbers have been rounded to the nearest 10. Percentages rounded to the nearest whole number. Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to check for the equivalent table in earlier releases of this publication. Figures exclude children looked after under a series of short-term placements."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "Children looked after in England data guidance.",
                            target = "_blank"
                          ),
                        )
                      ))
                    )
                  ),
                  gov_row(
                    h2(
                      "Percentage of CLA with 3 or more placements during the year by region"
                    ),
                    p(
                      "This is a static chart and will not react to geographical level and location selected in the filters at the top."
                    ),
                    br(),
                    plotlyOutput("placement_changes_region_plot"),
                    br(),
                    br(),
                    details(
                      inputId = "tbl_placement_changes_reg",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "placement_changes_region_tbl",
                          filename = "cla_more_than_3_placements_regions.csv"
                        ),
                        reactableOutput("placement_changes_region_tbl")
                      )))
                    ),
                    details(
                      inputId = "placement_changes_reg_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Numbers have been rounded to the nearest 10. Percentages rounded to the nearest whole number. Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to check for the equivalent table in earlier releases of this publication. Figures exclude children looked after under a series of short-term placements."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "Children looked after in England data guidance.",
                            target = "_blank"
                          ),
                        )
                      ))
                    )
                  ),
                  gov_row(
                    h2(
                      "Percentage of CLA with 3 or more placements during the year by LA"
                    ),
                    p(sprintf(
                      "The charts below represent data from %s.",
                      max(placement_changes_data$time_period)
                    )),
                    radioGroupButtons(
                      "placement_changes_stats_toggle",
                      label = NULL,
                      choices = c(
                        "All local authorities",
                        "10 statistical neighbours"
                      ),
                      selected = "All local authorities",
                      justified = TRUE
                    ),
                    uiOutput("SN_placement_changes"),
                  )
                ),
                ## Distance of placements -----
                accordion_panel(
                  "Distance of placements from home",
                  gov_row(
                    h2("Placements more than 20 miles from home"),
                    p(
                      "Children should be supported to remain in school placements and to retain contact with friends and family networks where this is in their best interests. As such, where possible, children should be supported to remain close to their home address."
                    ),
                    insert_text(
                      inputId = "distance_definition",
                      text = paste(
                        "Distance is the distance in miles between the child's home and placement. In some cases this is not known, for example UASC, or not recorded for confidentiality reasons, such as some children placed for adoption."
                      )
                    ),
                    plotlyOutput("placement_distance_ts_plot"),
                    br(),
                    details(
                      inputId = "tbl_placement_dist",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "placement_dist_tbl",
                          filename = "placements_more_than_20_miles_from_home.csv"
                        ),
                        reactableOutput("placement_dist_tbl")
                      )))
                    ),
                    details(
                      inputId = "placement_dist_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Percentages have been rounded to the nearest whole number. Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. Figures exclude children looked after under a series of short-term placements."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "Children looked after in England data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                            "Children looked after methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    ),
                  ),
                  gov_row(
                    h2("Placements more than 20 miles from home by region"),
                    plotlyOutput("placement_dist_region_plot"),
                    br(),
                    details(
                      inputId = "tbl_placement_dist_reg",
                      label = "View chart as a table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "placement_dist_region_tbl",
                          filename = "placements_more_than_20_miles_from_home_regions.csv"
                        ),
                        reactableOutput("placement_dist_region_tbl")
                      )))
                    ),
                    details(
                      inputId = "placement_dist_reg_info",
                      label = "Additional information:",
                      help_text = (tags$ul(
                        tags$li(
                          "Percentages have been rounded to the nearest whole number. Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. Figures exclude children looked after under a series of short-term placements."
                        ),
                        tags$br(),
                        p(
                          "For more information on the data and definitions, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                            "Children looked after in England data guidance.",
                            target = "_blank"
                          ),
                          tags$br(),
                          "For more information on the methodology, refer to the",
                          a(
                            href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                            "Children looked after methodology.",
                            target = "_blank"
                          )
                        )
                      ))
                    ),
                  ),
                  gov_row(
                    h2(
                      "Placements more than 20 miles from home by local authority"
                    ),
                    p(sprintf(
                      "The charts below represent data from %s.",
                      max(placement_data$time_period)
                    )),
                    radioGroupButtons(
                      "placement_dist_stats_toggle",
                      label = NULL,
                      choices = c(
                        "All local authorities",
                        "10 statistical neighbours"
                      ),
                      selected = "All local authorities",
                      justified = TRUE
                    ),
                    uiOutput("SN_placement_distance"),
                  )
                ),
                ## Type of placement ----------------
                accordion_panel(
                  "Percentage of children living in foster, secure homes, children's homes, or supported accommodation",
                  h2(
                    "Percentage of children living in foster, secure homes, children's homes, or supported accommodation"
                  ),
                  p(
                    "This indicator looks at the proportion of children living in different placement types. Where possible, the aim is to support children in care to live in foster care arrangements."
                  ),
                  gov_row(
                    # Box here to have an extra dropdown just for this section to split the percentage for each placement
                    div(
                      class = "input_box",
                      style = "min-height:100%; height = 100%; overflow-y: visible",
                      p(
                        "This indicator contains breakdowns of data for the following placement types: ",
                        paste(
                          unique(placement_type_filter %>% str_sort()),
                          collapse = ", "
                        ),
                        "."
                      ),
                      p(
                        "Use the dropdown below to select which placement type you would like to see in this accordion:"
                      ),
                      selectizeInput(
                        inputId = "placement_type_breakdown",
                        label = "Select a placement type:",
                        choices = unique(placement_type_filter),
                        selected = NULL,
                        multiple = FALSE,
                        options = NULL
                      ),
                      gov_row(
                        insert_text(
                          inputId = "Placement_types",
                          text = paste(
                            "<b>",
                            "Placement types",
                            "</b><br>",
                            htmlOutput("outcome4_choice_placement_type_text")
                          )
                        ),
                        plotlyOutput("placement_type_ts_plot"),
                        br(),
                        details(
                          inputId = "tbl_placement_type",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "placement_type_tbl",
                              filename = "placement_type.csv"
                            ),
                            reactableOutput("placement_type_tbl")
                          )))
                        ),
                        details(
                          inputId = "placement_type_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "Numbers have been rounded to the nearest 10. Percentages rounded to the nearest whole number. Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to check for the equivalent table in earlier releases of this publication. Figures exclude children looked after under a series of short-term placements."
                            ),
                            tags$li(
                              "For the placement type of children who are looked after, the Dashboard provides information on foster care, secure homes and children’s homes, independent and semi-independent living arrangements / supported accommodation. It does not provide a separate breakdown for the smaller number of other placements, which include placed for adoption, placed with parents or other person with parental responsibility, other residential settings.  These figures can be found on ",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                                "Children looked after in England data guidance.",
                                target = "_blank"
                              )
                            ),
                            tags$li(
                              "The category 'Independent and semi-independent living arrangements/ supported accommodation' reports data for young people in placements in former semi-independent living arrangements and living independently up to and including 2023. From 2024 all placements are supported accommodation (registered with Ofsted). From 28 October 2023 it became illegal for young people to be placed in former semi independent and independent living placements. Supported accommodation providers were required to submit a completed application to Ofsted by 28 October 2023. From 2024, young people who were placed in former semi independent and independent living placements with providers who had not submitted a completed application by the deadline are reported within the 'Other' category."
                            ),
                            tags$li(
                              "Prior to 2026, children in unregistered placements, or in placements made by the courts under Section 38(2) to be placed with a relative or other non-assessed person were included within the 'Other placement' category."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                                "Children looked after in England data guidance.",
                                target = "_blank"
                              ),
                            )
                          ))
                        )
                      ),
                      gov_row(
                        h2(
                          "Percentage of children living in foster, secure homes, children's homes, or supported accommodation by region"
                        ),
                        p(
                          "This chart will only react to the placement type filter, not the geographical level and location selected in the filters at the top."
                        ),
                        br(),
                        insert_text(
                          inputId = "Placement_types",
                          text = paste(
                            "<b>",
                            "Placement types",
                            "</b><br>",
                            htmlOutput(
                              "outcome4_choice_placement_type_by_region_text"
                            )
                          )
                        ),
                        plotlyOutput("placement_type_region_plot"),
                        br(),
                        br(),
                        details(
                          inputId = "tbl_placement_type_reg",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "placement_type_region_tbl",
                              filename = paste0("placement_type_regions.csv")
                            ),
                            reactableOutput("placement_type_region_tbl")
                          )))
                        ),
                        details(
                          inputId = "placement_type_reg_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "Numbers have been rounded to the nearest 10. Percentages rounded to the nearest whole number. Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to check for the equivalent table in earlier releases of this publication. Figures exclude children looked after under a series of short-term placements."
                            ),
                            tags$li(
                              "For the placement type of children who are looked after, the Dashboard provides information on foster care, secure homes and children’s homes, independent and semi-independent living arrangements / supported accommodation. It does not provide a separate breakdown for the smaller number of other placements, which include placed for adoption, placed with parents or other person with parental responsibility, other residential settings.  These figures can be found on ",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                                "Children looked after in England data guidance.",
                                target = "_blank"
                              )
                            ),
                            tags$li(
                              "The category 'Independent and semi-independent living arrangements/ supported accommodation' reports data for young people in placements in former semi-independent living arrangements and living independently up to and including 2023. From 2024 all placements are supported accommodation (registered with Ofsted). From 28 October 2023 it became illegal for young people to be placed in former semi independent and independent living placements. Supported accommodation providers were required to submit a completed application to Ofsted by 28 October 2023. From 2024, young people who were placed in former semi independent and independent living placements with providers who had not submitted a completed application by the deadline are reported within the 'Other' category."
                            ),
                            tags$li(
                              "Prior to 2026, children in unregistered placements, or in placements made by the courts under Section 38(2) to be placed with a relative or other non-assessed person were included within the 'Other placement' category."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                                "Children looked after in England data guidance.",
                                target = "_blank"
                              ),
                            )
                          ))
                        )
                      ),
                      gov_row(
                        h2(
                          "Percentage of children living in foster, secure homes, children's homes, or supported accommodation by LA"
                        ),
                        p(sprintf(
                          "The charts below represent data from %s.",
                          max(placement_data$time_period)
                        )),
                        insert_text(
                          inputId = "Placement_types",
                          text = paste(
                            "<b>",
                            "Placement types",
                            "</b><br>",
                            htmlOutput(
                              "outcome4_choice_placement_type_by_la_text"
                            )
                          )
                        ),
                        radioGroupButtons(
                          "placement_type_stats_toggle",
                          label = NULL,
                          choices = c(
                            "All local authorities",
                            "10 statistical neighbours"
                          ),
                          selected = "All local authorities",
                          justified = TRUE
                        ),
                        uiOutput("SN_placement_type"),
                      )
                    ),
                    br(),
                  ),
                ),
                ## Time between placements ---------------
                accordion_panel(
                  "Average time between placement order and match for those children who are adopted",
                  gov_row(
                    div(
                      h2(
                        "Average time between placement order and match for those children who are adopted"
                      ),
                      p(
                        "For those children for whom adoption has been assessed as the right option, ensuring that the child moves to an appropriate home as soon as possible will increase stability for the child."
                      ),
                      class = "input_box",
                      style = "min-height:100%; height = 100%; overflow-y: visible",
                      insert_text(
                        inputId = "placement_order_match_nationl_message",
                        text = "Due to data availability, only national level stats are available for this chart. However, you can choose different ages to view on the chart using the dropdown below. (Note that this will not affect the headline box at the top)."
                      ),
                      selectizeInput(
                        inputId = "select_age_group_o4",
                        label = "Select an age group:",
                        choices = c(
                          "Aged under 1",
                          "Aged 1",
                          "Aged 2",
                          "Aged 3",
                          "Aged 4",
                          "Aged 5",
                          "Aged 6",
                          "Aged 7 and over",
                          "Total (all ages)"
                        ),
                        selected = NULL,
                        multiple = FALSE,
                        options = NULL
                      ),
                      gov_row(
                        plotlyOutput("placement_order_match_ts_plot"),
                        br(),
                        details(
                          inputId = "tbl_placement_order_match",
                          label = "View chart as a table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "placement_order_match_tbl",
                              filename = paste0(
                                "avg_time_between_placement_order_and_match.csv"
                              )
                            ),
                            reactableOutput("placement_order_match_tbl")
                          )))
                        ),
                        details(
                          inputId = "placement_order_match_info",
                          label = "Additional information:",
                          help_text = (tags$ul(
                            tags$li(
                              "Due to data availability, only national level stats are available for this chart."
                            ),
                            tags$li(
                              "Average time rounded to the nearest month."
                            ),
                            tags$li(
                              "Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication."
                            ),
                            tags$br(),
                            p(
                              "For more information on the data and definitions, refer to the",
                              a(
                                href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                                "Children looked after in England data guidance.",
                                target = "_blank"
                              ),
                            )
                          ))
                        )
                      ),
                    ),
                    br(),
                  ),
                ),
                open = FALSE
              )
            ),
            # Domain 2 -----
            tabPanel(
              "Child wellbeing",
              fluidRow(
                column(
                  width = 6,
                  value_box(
                    title = "Average SDQ score",
                    value = htmlOutput("wellbeing_score_stat")
                  )
                ),
                br(),
              ),
              fluidRow(
                br(),
                p(
                  "Understanding the emotional and behavioural need of CLA is important to ensure that they are receiving the care and support they need to thrive. The SDQ score uses a series of carer-reported measures to calculate an overall score to assess the emotional wellbeing of CLA."
                ),
              ),
              accordion(
                accordion_panel(
                  "Strengths and difficulties questionnaire (SDQ score)",
                  gov_row(
                    h2("Strengths and difficulties questionnaire (SDQ score)"),
                    insert_text(
                      inputId = "sdq_definition",
                      text = paste(
                        tags$b(
                          "Strengths and Difficulties Questionnaire (SDQ) scores"
                        ),
                        " -  The SDQ is a behavioural screening questionnaire. Its primary purpose is to give social workers and health professionals information about a child’s wellbeing. A score of 0 to 13 is considered normal, 14 to 16 is borderline, and 17 to 40 is a cause for concern."
                      )
                    ),
                    plotlyOutput("sdq_time_series_plot"),
                    br(),
                    details(
                      inputId = "sdq_ts_tbl",
                      label = "View chart as table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "sqd_ts_table",
                          filename = paste0("wellbeing_sdq_score.csv")
                        ),
                        reactableOutput("sqd_ts_table")
                      )))
                    ),
                    details(
                      inputId = "ts_additional_info",
                      label = "Additional information:",
                      help_text = (p(
                        tags$li(
                          "Average SDQ scores have been rounded to the nearest one decimal place."
                        ),
                        tags$li(
                          "An SDQ score is required of all children aged 4-16 on the date of last assessment. Date of assessment is not collected so data in this table is restricted to children aged 5 to 16 years."
                        ),
                        tags$li(
                          "A higher score indicates more emotional difficulties. 0-13 is considered normal, 14-16 is borderline cause for concern and 17-40 is cause for concern."
                        ),
                        tags$br(),
                        "For more information on the data and definitions, refer to the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                          "Children looked after guidance.",
                          target = "_blank"
                        ),
                        tags$br(),
                        "For more information on the methodology, refer to the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                          "Children looked after methodology.",
                          target = "_blank"
                        )
                      ))
                    )
                  ),
                  gov_row(
                    h2("SDQ score by Region"),
                    br(),
                    plotlyOutput("SDQ_region_plot"),
                    br(),
                    details(
                      inputId = "sdq_region_tbl",
                      label = "View chart as table",
                      help_text = (HTML(paste0(
                        csvDownloadButton(
                          "SDQ_region_tbl",
                          filename = paste0("wellbeing_sdq_score_regions.csv")
                        ),
                        reactableOutput("SDQ_region_tbl")
                      )))
                    ),
                    details(
                      inputId = "sdq_reg_info",
                      label = "Additional information: ",
                      help_text = p(
                        tags$li(
                          "Average SDQ scores have been rounded to the nearest one decimal place."
                        ),
                        tags$li(
                          "An SDQ score is required of all children aged 4-16 on the date of last assessment. Date of assessment is not collected so data in this table is restricted to children aged 5 to 16 years."
                        ),
                        tags$li(
                          "A higher score indicates more emotional difficulties. 0-13 is considered normal, 14-16 is borderline cause for concern and 17-40 is cause for concern."
                        ),
                        tags$br(),
                        "For more information on the data and definitions, refer to the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                          "Children looked after guidance.",
                          target = "_blank"
                        ),
                        tags$br(),
                        "For more information on the methodology, refer to the",
                        a(
                          href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                          "Children looked after methodology.",
                          target = "_blank"
                        )
                      )
                    )
                  ),
                  gov_row(
                    h2("SDQ score by local authority"),
                    br(),
                    radioGroupButtons(
                      "sdq_score_toggle",
                      label = NULL,
                      choices = c(
                        "All local authorities",
                        "10 statistical neighbours"
                      ),
                      selected = "All local authorities",
                      justified = TRUE
                    ),
                    uiOutput("SN_wellbeing_SDQ")
                  )
                ),
                open = FALSE
              )
            ),
            # Domain 3 ------
            tabPanel(
              "Quality of life for care experienced people",
              fluidRow(
                column(
                  width = 6,
                  value_box(
                    title = "Care leavers in education, employment or training (17 to 18 years)",
                    value = htmlOutput("care_leavers_employment_txt1")
                  )
                ),
                column(
                  width = 6,
                  value_box(
                    title = "Care leavers in education, employment or training (19 to 21 years)",
                    value = htmlOutput("care_leavers_employment_txt2")
                  )
                ),
              ),
              fluidRow(
                column(
                  width = 6,
                  value_box(
                    title = "Care leavers in accommodation considered suitable (17 to 18 years)",
                    value = htmlOutput("care_leavers_accommodation_txt1")
                  )
                ),
                column(
                  width = 6,
                  value_box(
                    title = "Care leavers in accommodation considered suitable (19 to 21 years)",
                    value = htmlOutput("care_leavers_accommodation_txt2")
                  )
                ),
                br(),
                p(
                  "Care leavers should be supported to access education, employment and
                  training that supports them and allows them to achieve their aspirations and goals."
                ),
                insert_text(
                  inputId = "care_leavers_def",
                  text = paste(
                    tags$b("Data collected on care leavers"),
                    tags$br(),
                    "Local authorities provide information about children who were previously looked after, who turned 17 to 21 in the year.
                              These were CLA for at least 13 weeks after their 14th birthday, including some time after their 16th birthday.
                              The information provided relates to contact around their birthday in the year."
                  )
                ),
              ),
              fluidRow(
                div(
                  class = "input_box",
                  style = "min-height:100%; height = 100%; overflow-y: visible",
                  p(
                    "This domain contains breakdowns of data for the following age ranges: 17 to 18 years and 19 to 21 years."
                  ),
                  p(
                    "Use the dropdown below to select which age range of care leavers you would like to see in the accordions below:"
                  ),
                  selectizeInput(
                    inputId = "leavers_age",
                    label = "Select an age range:",
                    choices = unique(
                      care_leavers_accommodation_data$age %>% str_sort()
                    ),
                    selected = NULL,
                    multiple = FALSE,
                    options = NULL
                  ),
                  accordion(
                    ### care leavers activity ------------
                    accordion_panel(
                      "Care leavers employment, education and training rate",
                      gov_row(
                        uiOutput("care_leavers_header1"),
                        plotlyOutput("care_activity_ts_plot"),
                        br(),
                        details(
                          inputId = "cl_activity_tbl",
                          label = "View chart as table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "cl_activity_ts_tbl",
                              filename = paste0("care_leavers_activity.csv")
                            ),
                            reactableOutput("cl_activity_ts_tbl")
                          )))
                        ),
                        details(
                          inputId = "cl_activity_info",
                          label = "Additional information:",
                          help_text = (p(
                            tags$li(
                              "Numbers have been rounded to the nearest 10. Percentages rounded to the nearest whole number. Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to check for the equivalent table in earlier releases of this publication. Figures exclude young people who were looked after under an agreed series of short term placements, those who have died since leaving care, those who have returned home to parents or someone with parental responsibility for a continuous period of at least 6 months and those whose care was transferred to another local authority. Figures for the number of care leavers who have died each year can be found in the methodology document."
                            ),
                            tags$li(
                              "'Local authority not in touch' excludes young people where activity information is known, as a third party provided it even though the local authority is not directly in touch with the young person."
                            ),
                            tags$li(
                              "In touch, activity and accommodation information for 17-21 year old care leavers relates to contact around their birthday."
                            ),
                            tags$li(
                              "Figures for 2023 exclude Barnsley who were unable to provide data in time for publication."
                            ),
                            tags$br(),
                            "For more information on the data and definitions, refer to the",
                            a(
                              href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                              "Children looked after guidance.",
                              target = "_blank"
                            ),
                            tags$br(),
                            "For more information on the methodology, refer to the",
                            a(
                              href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                              "Children looked after methodology.",
                              target = "_blank"
                            )
                          ))
                        )
                      ),
                      gov_row(
                        uiOutput("care_leavers_header2"),
                        plotlyOutput("cl_activity_region_plot"),
                        br(),
                        details(
                          inputId = "cl_act_region_tbl",
                          label = "View chart as table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "cl_activity_region_tbl",
                              filename = "care_leavers_activity_region.csv"
                            ),
                            reactableOutput("cl_activity_region_tbl")
                          )))
                        ),
                        details(
                          inputId = "cl_act_region_info",
                          label = "Additional information:",
                          help_text = (p(
                            tags$li(
                              "Numbers have been rounded to the nearest 10. Percentages rounded to the nearest whole number. Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication. However, users looking for a longer time series may wish to check for the equivalent table in earlier releases of this publication. Figures exclude young people who were looked after under an agreed series of short term placements, those who have died since leaving care, those who have returned home to parents or someone with parental responsibility for a continuous period of at least 6 months and those whose care was transferred to another local authority. Figures for the number of care leavers who have died each year can be found in the methodology document."
                            ),
                            tags$li(
                              "'Local authority not in touch' excludes young people where activity information is known, as a third party provided it even though the local authority is not directly in touch with the young person."
                            ),
                            tags$li(
                              "In touch, activity and accommodation information for 17-21 year old care leavers relates to contact around their birthday."
                            ),
                            tags$li(
                              "Figures for 2023 exclude Barnsley who were unable to provide data in time for publication."
                            ),
                            tags$br(),
                            "For more information on the data and definitions, refer to the",
                            a(
                              href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                              "Children looked after guidance.",
                              target = "_blank"
                            ),
                            tags$br(),
                            "For more information on the methodology, refer to the",
                            a(
                              href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                              "Children looked after methodology.",
                              target = "_blank"
                            )
                          ))
                        )
                      ),
                      gov_row(
                        uiOutput("care_leavers_header3"),
                        radioGroupButtons(
                          "cl_activity_toggle",
                          label = NULL,
                          choices = c(
                            "All local authorities",
                            "10 statistical neighbours"
                          ),
                          selected = "All local authorities",
                          justified = TRUE
                        ),
                        uiOutput("SN_care_leavers_activity")
                      )
                    ),
                    ### care leavers Accommodation ------------
                    accordion_panel(
                      "Percentage of care leavers in suitable accommodation",
                      gov_row(
                        uiOutput("care_leavers_header4"),
                        plotlyOutput("care_accommodation_ts_plot"),
                        br(),
                        details(
                          inputId = "cl_accommodation_tbl",
                          label = "View chart as table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "cl_accommodation_ts_tbl",
                              filename = paste0("care_leavers_accomm.csv")
                            ),
                            reactableOutput("cl_accommodation_ts_tbl")
                          )))
                        ),
                        details(
                          inputId = "cl_accommodation_info",
                          label = "Additional information:",
                          help_text = (p(
                            tags$li(
                              "Numbers have been rounded to the nearest 10. Percentages rounded to the nearest whole number.
                                    Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication.
                                    However, users looking for a longer time series may wish to check for the equivalent table in earlier releases of this publication.
                                    Figures exclude young people who were looked after under an agreed series of short term placements, those who have died since leaving care,
                                    those who have returned home to parents or someone with parental responsibility for a continuous period of at least 6 months and those whose care was transferred to another local authority.
                                    Figures for the number of care leavers who have died each year can be found in the methodology document."
                            ),
                            tags$li(
                              "Accommodation suitable/not suitable figures also exclude young people who have gone abroad, been deported or their residence is not know as in these cases the suitability of the accommodation will be unknown.
                                  This means the total of care leavers in this table will be slightly lower than the total in the care leaver accommodation table. Regulation 9(2) of the Care Leavers Regulations defines what is meant by 'Suitable accommodation'.
                                  'No information' includes young people whose accommodation is not known because either the local authority is not in touch, or the young person has refused contact or no longer requires services."
                            ),
                            tags$li(
                              "In touch, activity and accommodation information for 17-21 year old care leavers relates to contact around their birthday."
                            ),
                            tags$li(
                              "Figures for 2023 exclude Barnsley who were unable to provide data in time for publication."
                            ),
                            tags$br(),
                            "For more information on the data and definitions, refer to the",
                            a(
                              href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                              "Children looked after guidance.",
                              target = "_blank"
                            ),
                            tags$br(),
                            "For more information on the methodology, refer to the",
                            a(
                              href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                              "Children looked after methodology.",
                              target = "_blank"
                            )
                          ))
                        )
                      ),
                      gov_row(
                        uiOutput("care_leavers_header5"),
                        plotlyOutput("cl_accommodation_region_plot"),
                        br(),
                        details(
                          inputId = "cl_accommodation_reg_tbl",
                          label = "View chart as table",
                          help_text = (HTML(paste0(
                            csvDownloadButton(
                              "cl_accommodation_region_tbl",
                              filename = paste0(
                                "care_leavers_accomm_regions.csv"
                              )
                            ),
                            reactableOutput("cl_accommodation_region_tbl")
                          )))
                        ),
                        details(
                          inputId = "cla_accomm_reg_info",
                          label = "Additional information:",
                          help_text = (p(
                            tags$li(
                              "Numbers have been rounded to the nearest 10. Percentages rounded to the nearest whole number.
                                    Historical data may differ from older publications which is mainly due to amendments made by local authorities after the previous publication.
                                    However, users looking for a longer time series may wish to check for the equivalent table in earlier releases of this publication.
                                    Figures exclude young people who were looked after under an agreed series of short term placements, those who have died since leaving care,
                                    those who have returned home to parents or someone with parental responsibility for a continuous period of at least 6 months and those whose care was transferred to another local authority.
                                    Figures for the number of care leavers who have died each year can be found in the methodology document."
                            ),
                            tags$li(
                              "Accommodation suitable/not suitable figures also exclude young people who have gone abroad, been deported or their residence is not know as in these cases the suitability of the accommodation will be unknown.
                                  This means the total of care leavers in this table will be slightly lower than the total in the care leaver accommodation table. Regulation 9(2) of the Care Leavers Regulations defines what is meant by 'Suitable accommodation'.
                                  'No information' includes young people whose accommodation is not known because either the local authority is not in touch, or the young person has refused contact or no longer requires services."
                            ),
                            tags$li(
                              "In touch, activity and accommodation information for 17-21 year old care leavers relates to contact around their birthday."
                            ),
                            tags$li(
                              "Figures for 2023 exclude Barnsley who were unable to provide data in time for publication."
                            ),
                            tags$br(),
                            "For more information on the data and definitions, refer to the",
                            a(
                              href = "https://explore-education-statistics.service.gov.uk/find-statistics/children-looked-after-in-england-including-adoptions/data-guidance",
                              "Children looked after guidance.",
                              target = "_blank"
                            ),
                            tags$br(),
                            "For more information on the methodology, refer to the",
                            a(
                              href = "https://explore-education-statistics.service.gov.uk/methodology/children-looked-after-in-england-including-adoptions",
                              "Children looked after methodology.",
                              target = "_blank"
                            )
                          ))
                        )
                      ),
                      gov_row(
                        uiOutput("care_leavers_header6"),
                        radioGroupButtons(
                          "cl_accommodation_toggle",
                          label = NULL,
                          choices = c(
                            "All local authorities",
                            "10 statistical neighbours"
                          ),
                          selected = "All local authorities",
                          justified = TRUE
                        ),
                        uiOutput("SN_care_leavers_accommodation")
                      )
                    ),
                    open = FALSE
                  )
                ),
                br()
              ),
              fluidRow(
                br()
              ),
            ),
          )
        )
      )
    )
  )
}
