# SELECT REGION
# region <- "NewEngland"
# region <- "MidAtlantic"

###########################################
#' Run all report plots
#'
#' This function creates all plots that are included in both the NE and MAB SOE Reports
#'
#' @param region Region for which to create report plots ("MidAtlantic" or "NewEngland")
create_plots_mab_and_ne <- function(region) {
  out_dir <- here::here("images", region)

  if (!dir.exists(out_dir)) {
    dir.create(out_dir)
  }

  region2 <- dplyr::case_when(
    region == "MidAtlantic" ~ "Mid-Atlantic",
    region == "NewEngland" ~ "New England"
  )

  full_region <- dplyr::case_when(
    region == "MidAtlantic" ~ "the Mid-Atlantic Bight",
    region == "NewEngland" ~ "New England"
  )

  ### Indicators ----

  # total landings
  save_plot(
    plot_expression = {
      plt <- ecodata::plot_comdat(
        report = region,
        varName = "landings",
        plottype = "total",
        n = 10
      )
      if (region == "MidAtlantic") {
        plt
      } else {
        plt +
          ggplot2::facet_wrap(~EPU, nrow = 2)
      }
    },
    indicator = "total-landings",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = ifelse(region == "NewEngland", 5.25, 2.75),
  )

  # commercial landings
  save_plot(
    plot_expression = {
      ecodata::plot_comdat(
        report = region,
        varName = "landings_guild",
        plottype = "total",
        n = 10
      ) +
        ggplot2::geom_point(size = 0.05) +
        ggplot2::geom_line(size = 0.05)
    },
    indicator = "comm-landings",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 7.25
  )

  # climate vulnerability landings
  save_plot(
    plot_expression = {
      ecodata::plot_community_risks(
        report = region,
        plottype = "regionland",
        n = 30
      ) +
        ggplot2::ylab("Total Vulnerability \n (Regional Landings)")
    },
    indicator = "climatevul-land",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 2.75
  )

  # rec landings
  save_plot(
    plot_expression = {
      ecodata::plot_recdat(
        report = region,
        varName = "landings",
        n = 10
      )
    },
    indicator = "rec-landings",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 2.75
  )

  # rec hms and sharks

  ## TODO: large pelagics plot isn't outputting the same number of columns as the rec hms plot
  save_plot(
    plot_expression = {
      rec_hms_plot <- ecodata::plot_rec_hms(report = region, n = 10) +
        ggplot2::scale_color_discrete(
          limits = c("LargeCoastal", "Prohibited"),
          labels = c("Large Coastal", "Prohibited")
        ) +
        ggplot2::ggtitle(paste(
          region2,
          "Marine Recreational Information Program (MRIP) Rec. Shark Landings"
        )) +
        ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white"))
      rec_lps_sharks_plot <- ecodata::plot_lps_sharks(
        report = region,
        n = 10
      ) +
        ggplot2::ggtitle(paste(
          region2,
          "Large Pelagics Survey Rec. Shark Landings"
        )) +
        ggplot2::theme(
          legend.background = ggplot2::element_rect(fill = "white")
        )
      ggpubr::ggarrange(
        rec_lps_sharks_plot,
        rec_hms_plot,
        ncol = 1,
        common.legend = TRUE,
        legend = "bottom"
      )
    },
    indicator = "rec-hms",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 5.25
  )

  ### Implications ----

  # 1. Stock Status Plot
  save_plot(
    plot_expression = {
      stock_status_plot <- ecodata::plot_stock_status(report = region)
      if (region == "MidAtlantic") {
        stock_status_plot$p
      } else {
        stock_status_plot$p
      }
    },
    indicator = "stock-status",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 6.25,
    output_summary = FALSE
  )

  # 2. ABC/ACL Stacked Plot
  save_plot(
    plot_expression = {
      ecodata::plot_abc_acl(
        report = region,
        plottype = "Stacked"
      )
    },
    indicator = "abcacl-stacked",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 4.75,
    output_summary = FALSE
  )

  # 3. ABC/ACL Catch Plot
  save_plot(
    plot_expression = {
      ecodata::plot_abc_acl(
        report = region,
        plottype = "Catch"
      )
    },
    indicator = "abcacl-catch",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 2.75,
    output_summary = FALSE
  )

  # Aggregate biomass
  ## TODO: ecodata::plot_aggregate_biomass facet update has not been integrated yet
  if (region == "MidAtlantic") {
    save_plot(
      plot_expression = {
        ecodata::plot_aggregate_biomass(report = region, EPU = "MAB", n = 10)
      },
      indicator = "nefsc-biomass-mab",
      report = region,
      save_dir = out_dir,
      width = 6.5,
      height = 7.25
    )
  }

  if (region == "NewEngland") {
    # georges bank
    save_plot(
      plot_expression = {
        ecodata::plot_aggregate_biomass(
          report = region,
          EPU = "GB",
          n = 10
        ) +
          ggplot2::theme(panel.spacing = grid::unit(0, 'lines'))
      },
      indicator = "nefsc-biomass-gb",
      report = region,
      save_dir = out_dir,
      width = 6.5,
      height = 7.25
    )
    # gulf of maine
    save_plot(
      plot_expression = {
        ecodata::plot_aggregate_biomass(
          report = region,
          EPU = "GOM",
          n = 10
        )
      },
      indicator = "nefsc-biomass-gom",
      report = region,
      save_dir = out_dir,
      width = 6.5,
      height = 7.25
    )
  }

  ## Commercial profits ----

  ### Indicators ----

  # # Geret's profitability indices (comdat profit) (EPU = MAB)
  # save_plot(
  #   plot_expression = {
  #     if (region == "MidAtlantic") {
  #       ecodata::plot_comdat_profit(
  #         report = region,
  #         n = 30
  #       ) +
  #         ggplot2::scale_color_discrete(
  #           limits = c("cost_index", "profit_index", "revenue_index"),
  #           labels = c("Cost Index", "Profit Index", "Revenue Index")
  #         ) +
  #         ggplot2::theme(
  #           legend.position = "bottom",
  #           legend.title = ggplot2::element_blank()
  #         )
  #     } else {
  #       gb <- ecodata::plot_comdat_profit(
  #         report = region,
  #         EPU = "GB",
  #         n = 30
  #       ) +
  #         ggplot2::scale_color_discrete(
  #           limits = c("cost_index", "profit_index", "revenue_index"),
  #           labels = c("Cost Index", "Profit Index", "Revenue Index")
  #         ) +
  #         ggplot2::theme(legend.position = "none")
  #
  #       gom <- ecodata::plot_comdat_profit(
  #         report = region,
  #         EPU = "GOM",
  #         n = 30
  #       ) +
  #         ggplot2::scale_color_discrete(
  #           limits = c("cost_index", "profit_index", "revenue_index"),
  #           labels = c("Cost Index", "Profit Index", "Revenue Index")
  #         ) +
  #         ggplot2::theme(
  #           legend.position = "bottom",
  #           legend.title = ggplot2::element_blank()
  #         )
  #       ggpubr::ggarrange(gb, gom, nrow = 2)
  #     }
  #   },
  #   indicator = "comdat-profit",
  #   report = region,
  #   save_dir = out_dir,
  #   width = 6.5,
  #   height = ifelse(region == "NewEngland", 8.25, 2.75)
  # )

  # # 1. Commercial Revenue Plot
  # save_plot(
  #   plot_expression = {
  #     comm_revenue_plot <- ecodata::plot_comdat(
  #       report = region,
  #       varName = "revenue",
  #       n = 10
  #     )
  #     if (region == "MidAtlantic") {
  #       comm_revenue_plot +
  #         ggplot2::scale_x_continuous(
  #           breaks = seq(1980, 2020, by = 5),
  #           expand = c(0.01, 0.01)
  #         ) +
  #         ggplot2::theme(
  #           legend.position = "bottom",
  #           legend.title = ggplot2::element_blank()
  #         )
  #     } else {
  #       comm_revenue_plot +
  #         ggplot2::facet_wrap(~EPU, nrow = 2)
  #     }
  #   },
  #   indicator = "comm-revenue",
  #   report = region,
  #   save_dir = out_dir,
  #   width = 6.5,
  #   height = ifelse(region == "NewEngland", 5.25, 2.75)
  # )

  ## Commercial profits and revenue ----
  save_plot(
    plot_expression = {
      # Comdat profit
      if (region == "MidAtlantic") {
        profit_plot <- ecodata::plot_comdat_profit(
          report = region,
          n = 23
        ) +
          ggplot2::scale_color_discrete(
            limits = c("cost_index", "profit_index", "revenue_index"),
            labels = c("Cost Index", "Profit Index", "Revenue Index")
          )
      } else {
        gb <- ecodata::plot_comdat_profit(
          report = region,
          EPU = "GB",
          n = 23
        ) +
          ggplot2::scale_color_discrete(
            limits = c("cost_index", "profit_index", "revenue_index"),
            labels = c("Cost Index", "Profit Index", "Revenue Index")
          ) +
          ggplot2::ylab(NULL)

        gom <- ecodata::plot_comdat_profit(
          report = region,
          EPU = "GOM",
          n = 23
        ) +
          ggplot2::scale_color_discrete(
            limits = c("cost_index", "profit_index", "revenue_index"),
            labels = c("Cost Index", "Profit Index", "Revenue Index")
          ) +
          ggplot2::ylab(NULL)

        profit_plot <- ggpubr::ggarrange(gb, gom, nrow = 2) |>
          ggpubr::annotate_figure(
            left = ggpubr::text_grob("Index", rot = 90)
          )
      }
      # Comm-revenue
      comm_revenue_base <- ecodata::plot_comdat(
        report = region,
        varName = "revenue",
        plottype = "total",
        n = 10
      )
      if (region == "MidAtlantic") {
        revenue_plot <- comm_revenue_base +
          ggplot2::scale_x_continuous(
            breaks = seq(1980, 2020, by = 5),
            expand = c(0.01, 0.01)
          )
      } else {
        revenue_plot <- comm_revenue_base +
          ggplot2::facet_wrap(~EPU, nrow = 2)
      }

      ggpubr::ggarrange(
        profit_plot,
        revenue_plot,
        ncol = 1,
        heights = if (region == "NewEngland") c(1.2, 1) else c(1, 1)
      )
    },
    indicator = "comdat-profit-revenue",
    report = region,
    save_dir = out_dir,
    output_summary = FALSE,
    width = 6.5,
    height = ifelse(region == "NewEngland", 9.5, 8.0)
  )

  # bennet
  save_plot(
    plot_expression = {
      if (region == "MidAtlantic") {
        ecodata::plot_bennet(
          report = region,
          varName = "total"
        )
      } else {
        gb <- ecodata::plot_bennet(
          report = region,
          varName = "total",
          EPU = "GB"
        ) +
          ggplot2::ggtitle("GB revenue components") +
          ggplot2::theme(
            legend.position = "none",
            legend.title = ggplot2::element_blank()
          )
        gom <- ecodata::plot_bennet(
          report = region,
          varName = "total",
          EPU = "GOM"
        ) +
          ggplot2::ggtitle("GOM revenue components")

        ggpubr::ggarrange(gb, gom, nrow = 2)
      }
    },
    indicator = "bennet",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    output_summary = FALSE,
    height = ifelse(region == "NewEngland", 6.25, 2.75)
  )

  # bennet all
  save_plot(
    plot_expression = {
      if (region == "MidAtlantic") {
        ecodata::plot_bennet(report = region) +
          ggplot2::theme(
            axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
          ) +
          ggplot2::facet_wrap(~Var, nrow = 2)
      } else {
        gb <- ecodata::plot_bennet(
          report = "NewEngland",
          varName = "guild",
          EPU = "GB"
        ) +
          ggplot2::theme(
            axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
          )
        gom <- ecodata::plot_bennet(
          report = "NewEngland",
          varName = "guild",
          EPU = "GOM"
        ) +
          ggplot2::theme(
            axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
          )
        ggpubr::ggarrange(
          gb,
          gom,
          ncol = 1,
          common.legend = TRUE,
          legend = "bottom"
        )
      }
    },
    output_summary = FALSE,
    indicator = "bennet-all",
    report = region,
    save_dir = out_dir,
    width = ifelse(region == "NewEngland", 9.25, 4.25),
    height = 6.5
  )

  # 4. Climate Vulnerability Revenue Plot
  save_plot(
    plot_expression = {
      ecodata::plot_community_risks(
        report = region,
        plottype = "regionrev",
        n = 30
      ) +
        ggplot2::ylab("Total Vulnerability \n (Regional Revenue)")
    },
    indicator = "climatevul-rev",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 2.75
  )

  ## Recreational opportunities ----

  ### Indicators ----

  # 1. Recreational Operational Plot
  save_plot(
    plot_expression = {
      ecodata::plot_recdat(
        report = region,
        varName = "effort",
        n = 10
      )
    },
    indicator = "rec-op",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 2.75
  )

  # 2. Recreational Diversity Plot
  save_plot(
    plot_expression = {
      plt <- ecodata::plot_recdat(
        report = region,
        varName = "effortdiversity",
        n = 10
      )
      if (region == "MidAtlantic") {
        plt
      } else {
        plt +
          ggplot2::ylab('Effective Shannon Index')
      }
    },
    indicator = "rec-div",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 2.75
  )

  ## Stability ----

  ### Indicators ----

  # 1. Commercial Diversity Fleet Plot
  save_plot(
    plot_expression = {
      if (region == "MidAtlantic") {
        a <- ecodata::plot_commercial_div(
          report = region,
          varName = "Fleet count",
          n = 30
        ) +
          ggplot2::theme(
            plot.margin = ggplot2::unit(c(0.25, 0.5, 0.25, 0.5), "cm")
          )
      } else {
        a <- ecodata::plot_commercial_div(
          report = region,
          varName = "Fleet count",
          n = 30
        ) +
          ggplot2::theme(
            plot.margin = ggplot2::unit(c(0.25, 0.5, 0.25, 0.5), "cm")
          )
        b <- ecodata::plot_commercial_div(
          report = region,
          varName = "Fleet diversity in revenue",
          n = 30
        ) +
          ggplot2::theme(
            plot.margin = ggplot2::unit(c(0.25, 0.5, 0.25, 0.5), "cm")
          )
        ggpubr::ggarrange(a, b, nrow = 2)
      }
    },
    indicator = "comm-div-fleet",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = ifelse(region == "NewEngland", 5.25, 2.75)
  )

  # 2. Commercial Diversity Species Diversity Plot
  save_plot(
    plot_expression = {
      plt <- ecodata::plot_commercial_div(
        report = region,
        varName = "Permit revenue species diversity",
        n = 30
      )
      if (region == "MidAtlantic") {
        plt
      } else {
        plt + ggplot2::ylab('Effective Shannon Index')
      }
    },
    indicator = "commercial-div-species-div",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 2.75
  )

  # 3. Recreational Diversity Catch Plot
  save_plot(
    plot_expression = {
      ecodata::plot_recdat(report = region, varName = "catchdiversity", n = 10)
    },
    indicator = "recdat-div-catch",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 2.75
  )

  # total primary production
  # save_plot(
  #   plot_expression = {
  #     if (region == "MidAtlantic") {
  #       ecodata::plot_annual_chl_pp(
  #         report = region,
  #         varName = "pp",
  #         plottype = "total",
  #         EPU = "MAB",
  #         n = 30
  #       ) +
  #         # ggplot2::coord_cartesian(ylim = c(2e+07, 4e+07)) +
  #         ggplot2::ggtitle("MAB Primary Production") +
  #         ggplot2::ylab("Carbon (million mt)")
  #     } else {
  #       a <- ecodata::plot_annual_chl_pp(
  #         report = region,
  #         varName = "pp",
  #         plottype = "total",
  #         EPU = "GB",
  #         n = 30
  #       ) +
  #         ggplot2::ggtitle('Georges Bank total Primary Production') +
  #         ggplot2::ylab("Carbon (million mt)")
  #       b <- ecodata::plot_annual_chl_pp(
  #         report = region,
  #         varName = "pp",
  #         plottype = "total",
  #         EPU = "GOM",
  #         n = 30
  #       ) +
  #         ggplot2::ggtitle('Gulf of Maine total Primary Production') +
  #         ggplot2::ylab("Carbon (million mt)")
  #
  #       ggpubr::ggarrange(a, b, nrow = 2)
  #     }
  #   },
  #   indicator = "totpp",
  #   report = region,
  #   save_dir = out_dir,
  #   width = 6.5,
  #   height = ifelse(region == "NewEngland", 5.25, 2.75)
  # )

  # total primary production and monthly chlorophyll
  save_plot(
    plot_expression = {
      if (region == "MidAtlantic") {
        totpp_plot <- ecodata::plot_annual_chl_pp(
          report = region,
          varName = "pp",
          plottype = "total",
          EPU = "MAB",
          n = 27
        ) +
          ggplot2::coord_cartesian(
            ylim = c(2e+07, 4e+07),
            xlim = c(1998, 2025)
          ) +
          ggplot2::ggtitle("MAB Primary Production")

        chl_month_plot <- ecodata::plot_chl_pp(
          report = region,
          plottype = "monthly",
          EPU = "MAB",
          n = 30
        )
      } else {
        pp_gb <- ecodata::plot_annual_chl_pp(
          report = region,
          varName = "pp",
          plottype = "total",
          EPU = "GB",
          n = 27
        ) +
          ggplot2::ggtitle("Georges Bank total Primary Production") +
          ggplot2::ylab(NULL)

        pp_gom <- ecodata::plot_annual_chl_pp(
          report = region,
          varName = "pp",
          plottype = "total",
          EPU = "GOM",
          n = 27
        ) +
          ggplot2::ggtitle("Gulf of Maine total Primary Production") +
          ggplot2::ylab(NULL)

        totpp_plot <- ggpubr::ggarrange(pp_gb, pp_gom, nrow = 2) |>
          ggpubr::annotate_figure(
            left = ggpubr::text_grob("Carbon (mt)", rot = 90)
          )

        chl_gb <- ecodata::plot_chl_pp(
          report = region,
          plottype = "monthly",
          EPU = "GB",
          n = 30
        ) +
          ggplot2::ylab(NULL)

        chl_gom <- ecodata::plot_chl_pp(
          report = region,
          plottype = "monthly",
          EPU = "GOM",
          n = 30
        ) +
          ggplot2::ylab(NULL)

        chl_month_plot <- ggpubr::ggarrange(
          chl_gb,
          chl_gom,
          ncol = 1,
          common.legend = TRUE,
          legend = "bottom"
        ) |>
          ggpubr::annotate_figure(
            left = ggpubr::text_grob(
              expression("CHL (mg m"^-3 * ")"),
              rot = 90
            )
          )
      }

      ggpubr::ggarrange(
        totpp_plot,
        chl_month_plot,
        ncol = 1,
        heights = if (region == "NewEngland") c(1, 1.35) else c(1, 1.5)
      )
    },
    indicator = "totpp-chl-month",
    report = region,
    save_dir = out_dir,
    output_summary = FALSE,
    width = 6.5,
    height = ifelse(region == "NewEngland", 9.75, 7.0)
  )

  # 4. Zooplankton Diversity Plot
  save_plot(
    plot_expression = {
      zoo_diversity_plot <- ecodata::plot_zoo_diversity(report = region, n = 10)
      if (region == "MidAtlantic") {
        zoo_diversity_plot +
          ggplot2::ylab("Shannon Index")
      } else {
        zoo_diversity_plot +
          ggplot2::ggtitle("Zooplankton Diversity") +
          ggplot2::facet_wrap(~EPU, nrow = 1, scales = "free_y")
      }
    },
    indicator = "zoo-diversity",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = ifelse(region == "NewEngland", 4.25, 2.75)
  )

  # 5. Expected N Plot
  save_plot(
    plot_expression = {
      exp_n_plot <- ecodata::plot_exp_n(
        report = region,
        varName = "fall",
        n = 10
      ) +
        # force different colors for stats
        ggplot2::geom_point(ggplot2::aes(color = Var)) +
        ggplot2::scale_color_manual(values = c("tomato4", "deepskyblue4"))

      if (region == "MidAtlantic") {
        exp_n_plot +
          ggplot2::scale_x_continuous(
            breaks = seq(1968, 2018, by = 10),
            expand = c(0.01, 0.01)
          ) +
          ggplot2::ylab("Number of species / 1000 Individuals") +
          ggplot2::theme(
            axis.title.y = ggplot2::element_text(size = 8),
            legend.position = 'bottom'
          )
      } else {
        exp_n_plot +
          ggplot2::scale_x_continuous(
            breaks = seq(1968, 2018, by = 10),
            expand = c(0.01, 0.01)
          ) +
          ggplot2::ylab("Number of species / 1000 Individuals") +
          ggplot2::facet_wrap(~EPU, nrow = 2)
      }
    },
    indicator = "exp-n",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = ifelse(region == "NewEngland", 5.25, 2.75)
  )

  #zooplankton community PCA
  save_plot(
    plot_expression = {
      if (region == "MidAtlantic") {
        ecodata::plot_zoo_community(report = region, n = 10)
      } else {
        ecodata::plot_zoo_community(
          report = region,
          n = 10
        ) +
          ggplot2::facet_wrap(~EPU, nrow = 2)
      }
    },
    indicator = "zoo-community",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = ifelse(region == "NewEngland", 5.25, 2.75)
  )
  # #finfish traits - trophic level
  # save_plot(
  #   plot_expression = {
  #     if (region == "MidAtlantic") {
  #       ecodata::plot_finfish_traits(
  #         report = region,
  #         varName = "trophic_level",
  #         n = 10
  #       ) +
  #         ggplot2::facet_grid() +
  #         ggplot2::theme(legend.position = 'bottom') +
  #         ggplot2::ylab('Trophic Level')
  #     } else {
  #       ecodata::plot_finfish_traits(
  #         report = region,
  #         varName = "trophic_level",
  #         n = 10
  #       ) +
  #         ggplot2::theme(legend.position = 'bottom') +
  #         ggplot2::ylab('Trophic Level') +
  #         ggplot2::facet_wrap(~EPU, nrow = 2)
  #     }
  #   },
  #   indicator = "traits-tl",
  #   report = region,
  #   save_dir = out_dir,
  #   width = 6.5,
  #   height = ifelse(region == "NewEngland", 4.75, 2.75)
  # )
  #
  # #finfish traits - growth rate
  # save_plot(
  #   plot_expression = {
  #     if (region == "MidAtlantic") {
  #       ecodata::plot_finfish_traits(report = region, varName = "k", n = 10) +
  #         ggplot2::facet_grid() +
  #         ggplot2::theme(legend.position = 'bottom') +
  #         ggplot2::ylab('Growth coefficient (k)')
  #     } else {
  #       ecodata::plot_finfish_traits(report = region, varName = "k", n = 10) +
  #         ggplot2::theme(legend.position = 'bottom') +
  #         ggplot2::ylab('Growth coefficient (k)') +
  #         ggplot2::facet_wrap(~EPU, nrow = 2)
  #     }
  #   },
  #   indicator = "traits-k",
  #   report = region,
  #   save_dir = out_dir,
  #   width = 6.5,
  #   height = ifelse(region == "NewEngland", 4.75, 2.75)
  # )

  # finfish traits (growth coefficient and trophic level)
  save_plot(
    plot_expression = {
      if (region == "MidAtlantic") {
        traits_k_plot <- ecodata::plot_finfish_traits(
          report = region,
          varName = "k",
          n = 10
        ) +
          ggplot2::ylab("Growth coefficient (k)")

        traits_tl_plot <- ecodata::plot_finfish_traits(
          report = region,
          varName = "trophic_level",
          n = 10
        ) +
          ggplot2::ylab("Trophic Level")
      } else {
        traits_k_plot <- ecodata::plot_finfish_traits(
          report = region,
          varName = "k",
          n = 10
        ) +
          ggplot2::ylab("Growth coefficient (k)") +
          ggplot2::facet_wrap(~EPU, nrow = 2)

        traits_tl_plot <- ecodata::plot_finfish_traits(
          report = region,
          varName = "trophic_level",
          n = 10
        ) +
          ggplot2::ylab("Trophic Level") +
          ggplot2::facet_wrap(~EPU, nrow = 2)
      }

      ggpubr::ggarrange(
        traits_k_plot,
        traits_tl_plot,
        ncol = 1,
        common.legend = TRUE,
        legend = "bottom"
      )
    },
    indicator = "traits-all",
    report = region,
    save_dir = out_dir,
    output_summary = FALSE,
    width = 6.5,
    height = ifelse(region == "NewEngland", 9.0, 8.0)
  )

  ## Community social and climate vulnerability ----

  # 1. Commercial Engagement Plot
  save_plot(
    plot_expression = {
      commercial_engagement_plot <- ecodata::plot_engagement(
        report = region,
        varName = "Commercial"
      ) +
        ggplot2::theme(
          plot.title = ggplot2::element_text(vjust = 0),
          legend.title = ggplot2::element_blank()
        )
    },
    indicator = "commercial-engagement",
    report = region,
    save_dir = out_dir,
    width = 7,
    height = 5.25
  )

  # 2. Recreational Engagement Plot
  save_plot(
    plot_expression = {
      recreational_engagement_plot <- ecodata::plot_engagement(
        report = region,
        varName = "Recreational"
      ) +
        ggplot2::theme(plot.title = ggplot2::element_text(vjust = 0))
    },
    indicator = "recreational-engagement",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 4.25,
    output_summary = FALSE
  )

  # 3. Community Climate Vulnerability Exposure Plot
  save_plot(
    plot_expression = {
      ecodata::plot_community_risks(
        report = region,
        n = 30
      )
    },
    indicator = "commvulex",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 3.25
  )

  ### Risks to managing seasonally ----

  # # transition dates
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_trans_dates(report = region, varName = "length", n = 10)
  #   },
  #   indicator = "transition",
  #   report = region,
  #   save_dir = out_dir,
  #   width = 6.5,
  #   height = ifelse(region == "NewEngland", 4.25, 2.75)
  # )

  # # Monthly Chlorophyll Plot
  # save_plot(
  #   plot_expression = {
  #     if (region == "MidAtlantic") {
  #       ecodata::plot_chl_pp(
  #         report = region,
  #         plottype = "monthly",
  #         EPU = "MAB",
  #         n = 30
  #       )
  #     } else {
  #       gb <- ecodata::plot_chl_pp(
  #         report = region,
  #         plottype = "monthly",
  #         EPU = "GB",
  #         n = 30
  #       )
  #       gom <- ecodata::plot_chl_pp(
  #         report = region,
  #         plottype = "monthly",
  #         EPU = "GOM",
  #         n = 30
  #       )
  #       ggpubr::ggarrange(
  #         gb,
  #         gom,
  #         ncol = 1,
  #         common.legend = TRUE,
  #         legend = "bottom"
  #       )
  #     }
  #   },
  #   indicator = "chl-month",
  #   report = region,
  #   save_dir = out_dir,
  #   output_summary = "line",
  #   width = 6.5,
  #   height = ifelse(region == "NewEngland", 7.25, 3.75)
  #)

  ### Risks to setting catch limits ----
  # productivity anomaly
  save_plot(
    plot_expression = {
      anomaly <- ecodata::plot_productivity_anomaly(
        report = region,
        varName = "anomaly",
        plottype = "council"
      ) +
        ggplot2::labs(
          title = paste0(region, " Productivity Anomaly from Survey Data")
        ) +
        if (region == "MidAtlantic") {
          ggplot2::labs(subtitle = "MAFMC managed species")
        } else {
          ggplot2::labs(subtitle = "NEFMC managed species")
        }

      assessment <- ecodata::plot_productivity_anomaly(
        report = region,
        varName = "assessment",
        plottype = "council"
      )
      if (region == "MidAtlantic") {
        ggpubr::ggarrange(
          anomaly,
          assessment,
          ncol = 1
        )
      } else {
        ggpubr::ggarrange(
          anomaly,
          assessment,
          ncol = 1,
          common.legend = TRUE,
          legend = "bottom"
        )
      }
    },
    indicator = "productivity-anomaly",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    output_summary = FALSE,
    height = ifelse(region == "NewEngland", 8.75, 7.75)
  )

  # condition factor
  save_plot(
    plot_expression = {
      if (region == "MidAtlantic") {
        ecodata::plot_condition(report = region) +
          ggplot2::theme(
            legend.text = ggplot2::element_text(size = 10),
            legend.title = ggplot2::element_text(size = 10),
            axis.text.x = ggplot2::element_text(size = 12),
            axis.text.y = ggplot2::element_text(size = 8),
            plot.title = ggplot2::element_text(size = 12),
            legend.position = "bottom",
          ) +
          ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE))
      } else {
        gb <- ecodata::plot_condition(report = region, EPU = "GB")

        gom <- ecodata::plot_condition(report = region, EPU = "GOM")

        ggpubr::ggarrange(
          gb,
          gom,
          ncol = 1,
          common.legend = TRUE,
          legend = "bottom"
        ) +
          ggplot2::theme(
            legend.text = ggplot2::element_text(size = 10),
            legend.title = ggplot2::element_text(size = 11),
            axis.text.x = ggplot2::element_text(size = 12),
            axis.text.y = ggplot2::element_text(size = 12),
            plot.title = ggplot2::element_text(size = 12)
          )
      }
    },
    indicator = ifelse(region == "NewEngland", "ne-cf", "mab-cf"),
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = ifelse(region == "NewEngland", 7.25, 6.25),
    output_summary = FALSE
  )

  # 5. Energy Density Plot
  ## mid only
  if (region == "MidAtlantic") {
    save_plot(
      plot_expression = {
        ecodata::plot_energy_density(report = region) +
          ggplot2::theme(legend.position = 'bottom')
      },
      indicator = "energy-density",
      report = region,
      save_dir = out_dir,
      width = 6.5,
      height = 4,
      output_summary = FALSE
    )
  }

  # 6. Forage Index Plot
  save_plot(
    plot_expression = {
      plt <- ecodata::plot_forage_index(report = region, n = 10) +
        # force different colors for stats
        ggplot2::geom_point(ggplot2::aes(color = Season)) +
        ggplot2::scale_color_manual(values = c("tomato4", "deepskyblue4"))
      if (region == "MidAtlantic") {
        plt
      } else {
        plt + ggplot2::facet_wrap(~EPU, nrow = 2)
      }
    },
    indicator = "foragebio",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = ifelse(region == "NewEngland", 5.25, 2.75)
  )

  # 7. Benthos Plot
  save_plot(
    plot_expression = {
      megabenthos_plot <- ecodata::plot_benthos_index(
        report = region,
        varName = "Megabenthos",
        n = 10
      ) +
        ggplot2::theme(legend.position = "none") +
        # force different colors for stats
        ggplot2::geom_point(ggplot2::aes(color = Season)) +
        ggplot2::scale_color_manual(values = c("tomato4", "deepskyblue4"))

      macrobenthos_plot <- ecodata::plot_benthos_index(
        report = region,
        varName = "Macrobenthos",
        n = 10
      ) +
        # force different colors for stats
        ggplot2::geom_point(ggplot2::aes(color = Season)) +
        ggplot2::scale_color_manual(values = c("tomato4", "deepskyblue4"))

      ggpubr::ggarrange(
        megabenthos_plot,
        macrobenthos_plot,
        common.legend = TRUE,
        legend = "bottom",
        nrow = 2
      )
    },
    indicator = "benthos",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 5.25
  )

  # 8. Zooplankton Anomaly Plot
  save_plot(
    plot_expression = {
      large_copepod_plot <- ecodata::plot_zooplankton_index(
        report = region,
        varName = "Lgcopeall",
        n = 10
      ) +
        ggplot2::ylab("Relative Biomass") +
        ggplot2::labs(title = "Large Copepods") +
        ggplot2::theme(strip.text.x = ggplot2::element_text(size = 10)) +
        # force different colors for stats
        ggplot2::geom_point(ggplot2::aes(color = Season)) +
        ggplot2::scale_color_manual(values = c("tomato4", "deepskyblue4"))

      small_copepod_plot <- ecodata::plot_zooplankton_index(
        report = region,
        varName = "Smallcopeall",
        n = 10
      ) +
        ggplot2::ylab("Relative Biomass") +
        ggplot2::labs(title = "Small Copepods") +
        ggplot2::theme(strip.text.x = ggplot2::element_text(size = 10)) +
        # force different colors for stats
        ggplot2::geom_point(ggplot2::aes(color = Season)) +
        ggplot2::scale_color_manual(values = c("tomato4", "deepskyblue4"))

      euphausiid_plot <- ecodata::plot_zooplankton_index(
        report = region,
        varName = "Euph",
        n = 10
      ) +
        ggplot2::theme(
          legend.background = ggplot2::element_rect(fill = "white")
        ) +
        ggplot2::ylab("Relative Biomass") +
        ggplot2::labs(title = "Euphasiids") +
        ggplot2::theme(strip.text.x = ggplot2::element_text(size = 10)) +
        # force different colors for stats
        ggplot2::geom_point(ggplot2::aes(color = Season)) +
        ggplot2::scale_color_manual(values = c("tomato4", "deepskyblue4"))

      ggpubr::ggarrange(
        large_copepod_plot,
        small_copepod_plot,
        euphausiid_plot,
        nrow = 3,
        common.legend = TRUE,
        legend = "bottom"
      )
    },
    indicator = "zoopanom",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 7.75
  )

  # Advection Index
  save_plot(
    plot_expression = {
      ecodata::plot_advection(report = region, n = 10, varName = 6)
    },
    indicator = "advection-index",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 3.25
  )

  # Combined SST and Transition Dates (seasonal OISST anomaly, long-term SST, transition dates)
  save_plot(
    plot_expression = {
      if (region == "MidAtlantic") {
        oisst_plot <- ecodata::plot_seasonal_oisst_anom(
          report = region,
          n = 10
        )
      } else {
        gb <- ecodata::plot_seasonal_oisst_anom(
          report = region,
          EPU = "GB",
          n = 10
        )
        gom <- ecodata::plot_seasonal_oisst_anom(
          report = region,
          EPU = "GOM",
          n = 10
        )
        oisst_plot <- ggpubr::ggarrange(gb, gom, nrow = 2)
      }

      long_term_sst_plot <- ecodata::plot_long_term_sst(n = 10)

      transition_plot <- ecodata::plot_trans_dates(
        report = region,
        varName = "length",
        n = 10
      )

      ggpubr::ggarrange(
        oisst_plot,
        long_term_sst_plot,
        transition_plot,
        ncol = 1,
        heights = if (region == "NewEngland") {
          c(1.75, 1, 1.50)
        } else {
          c(1.75, 1, 1)
        }
      )
    },
    indicator = "sst-transition",
    report = region,
    save_dir = out_dir,
    output_summary = FALSE,
    width = 6.5,
    height = ifelse(region == "NewEngland", 11.75, 10.25)
  )

  #
  # # Seasonal OISST Anomaly -
  # save_plot(
  #   plot_expression = {
  #     if (region == "MidAtlantic") {
  #       ecodata::plot_seasonal_oisst_anom(
  #         report = region,
  #         n = 10
  #       )
  #     } else {
  #       gb <- ecodata::plot_seasonal_oisst_anom(
  #         report = region,
  #         EPU = "GB",
  #         n = 10
  #       )
  #       gom <- ecodata::plot_seasonal_oisst_anom(
  #         report = region,
  #         EPU = "GOM",
  #         n = 10
  #       )
  #       ggpubr::ggarrange(gb, gom, nrow = 2)
  #     }
  #   },
  #   indicator = "seasonal-oisst-anom",
  #   report = region,
  #   save_dir = out_dir,
  #   width = 6.5,
  #   height = 4.75
  # )
  #
  # # longterm sst
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_long_term_sst(n = 10)
  #   },
  #   indicator = "long-term-sst",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   height = 2.75
  # )

  # # Seasonal Bottom Temp Anomaly
  # save_plot(
  #   plot_expression = {
  #     if (region == "MidAtlantic") {
  #       ecodata::plot_bottom_temp_model_anom(
  #         report = region,
  #         n = 10,
  #         varName = "seasonal",
  #         EPU = "MAB",
  #         plottype = "GLORYS"
  #       ) +
  #         ggplot2::theme(legend.position = 'bottom')
  #     } else {
  #       gb <- ecodata::plot_bottom_temp_model_anom(
  #         report = region,
  #         n = 10,
  #         varName = "seasonal",
  #         EPU = "GB",
  #         plottype = "GLORYS"
  #       )
  #       gom <- ecodata::plot_bottom_temp_model_anom(
  #         report = region,
  #         n = 10,
  #         varName = "seasonal",
  #         EPU = "GOM",
  #         plottype = "GLORYS"
  #       )
  #       ggpubr::ggarrange(
  #         gb,
  #         gom,
  #         nrow = 2,
  #         common.legend = TRUE,
  #         legend = "bottom"
  #       )
  #     }
  #   },
  #   indicator = "bottom-temp-anom",
  #   report = region,
  #   save_dir = out_dir,
  #   width = 6.5,
  #   height = 4.75
  # )
  #
  # # In situ bottom temperature
  # save_plot(
  #   plot_expression = {
  #     if (region == "MidAtlantic") {
  #       ecodata::plot_bottom_temp_insitu(report = region, n = 10)
  #     } else {
  #       ecodata::plot_bottom_temp_insitu(
  #         report = region,
  #         n = 10
  #       ) +
  #         ggplot2::facet_wrap(~EPU, nrow = 2)
  #     }
  #   },
  #   indicator = "bottom-temp-insitu",
  #   report = region,
  #   save_dir = out_dir,
  #   width = 6.5,
  #   height = ifelse(region == "NewEngland", 5.25, 2.75)
  # )

  # Seasonal Bottom Temp Anomaly & In situ bottom temperature
  save_plot(
    plot_expression = {
      if (region == "MidAtlantic") {
        bottom_temp_anom_plot <- ecodata::plot_bottom_temp_model_anom(
          report = region,
          n = 10,
          varName = "seasonal",
          EPU = "MAB",
          plottype = "GLORYS"
        )

        bottom_temp_insitu_plot <- ecodata::plot_bottom_temp_insitu(
          report = region,
          n = 10
        )

        ggpubr::ggarrange(
          bottom_temp_anom_plot,
          bottom_temp_insitu_plot,
          ncol = 1,
          heights = c(1.5, 1)
        )
      } else {
        ecodata::plot_bottom_temp_insitu(
          report = region,
          n = 10
        ) +
          ggplot2::facet_wrap(~EPU, nrow = 2)
      }
    },
    indicator = ifelse(
      region == "MidAtlantic",
      "bottom-temp-anom-insitu",
      "bottom-temp-insitu"
    ),
    report = region,
    save_dir = out_dir,
    output_summary = FALSE,
    width = 6.5,
    height = ifelse(region == "NewEngland", 5.25, 7.25)
  )

  # Other ocean uses: offshore wind ----

  # 1. Wind Species Revenue Plot
  ## TODO: ocean quahog is breaking in short term trend, only 3 data points
  ## and only one data point when filtering to last 10 years
  ## should fix data handling in the stats function
  save_plot(
    plot_expression = {
      ecodata::plot_wind_revenue(
        report = region,
        varName = "value",
        plottype = "nofacets",
        n = 30
      ) +
        # ecodata::geom_gls() +
        if (region == "MidAtlantic") {
          ggplot2::ggtitle("Mid Atlantic: Fishery Revenue in Active Projects")
        } else {
          ggplot2::ggtitle("New England: Fishery Revenue in Active Projects")
        }
    },
    indicator = "wea-spp-rev",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    height = 2.75
  )

  # 2. Wind Port Revenue
  save_plot(
    plot_expression = {
      ecodata::plot_wind_port(report = region)
    },
    indicator = "wea-port-rev",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    output_summary = FALSE,
    height = 7.25
  )

  ### New for 2027 indicators

  # Menhaden Biomass
  ## mid only
  # if (region == "MidAtlantic") {
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_menhaden_biomass(report = region, n = 10)
  #   },
  #   indicator = "menhaden-biomass",
  #   report = region,
  #   save_dir = out_dir,
  #   width = 6.5,
  #   height = 2.75
  # )
  # }
}
