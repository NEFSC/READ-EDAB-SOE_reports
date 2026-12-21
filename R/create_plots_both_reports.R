##################################
#' Run BothReports plots
#'
#' This function creates all plots that are the same for both the MAB and NE reports
#'
#' @param region Region for which to create report plots ("BothReports")
#'
#'

# region <- "BothReports"

# source(here::here(
#   "https://raw.githubusercontent.com/NOAA-EDAB/ecodata/refs/heads/feature/i201-export-stats/R/summary_functions.R"
# ))
# list.files(here::here("R"), full.names = TRUE) |>
#   purrr::walk(source)

create_plots_both <- function(region = "BothReports") {
  # setup ----

  out_dir <- here::here("images", region)
  if (!dir.exists(out_dir)) {
    dir.create(out_dir)
  }

  # 9. Thermal Habitat Persistence Plot
  save_plot(
    plot_expression = {
      plt <- ecodata::plot_thermal_habitat_gridded(report = "MidAtlantic")
    },
    indicator = "therm-hab-persist-2024",
    report = region,
    save_dir = out_dir,
    width = 6.5,
    output_summary = FALSE,
    height = 4.25
  )

  # 5. Energy Density Plot
  # THIS IS A STATIC PLOT IN 2026
  # save_plot(
  #   plot_expression = {
  #     # plot is the same even though it takes a region parameter
  #     ecodata::plot_energy_density(report = "NewEngland")
  #   },
  #   indicator = "energy-density",
  #   width = 6.5,
  #   height = 4
  # )

  # GOM ocean acidification
  ## skip -- image isn't available
  tryCatch(
    {
      GOMoa_image <- "https://github.com/NOAA-EDAB/ecodata/raw/dev/data-raw/workshop/images/Hunt_WBD_2024_pCO2_OMa_Weekly_Climatology-ChrisH_2025.pdf"

      img <- magick::image_read_pdf(GOMoa_image) |>
        magick::image_crop("1650x1100+400+1650")
      magick::image_write(
        img,
        path = here::here("images/BothReports/GOMoa_image.png"),
        format = "png"
      )
    },
    error = function(e) {
      message(
        "Error downloading or processing GOM ocean acidification image: ",
        e$message
      )
    }
  )

  # # harbor porpoise
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_harborporpoise()
  #   },
  #   indicator = "harborporpoise",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   output_summary = FALSE,
  #   height = 3.25
  # )
  #
  # # gray seal
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_grayseal()
  #   },
  #   indicator = "grayseal",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   output_summary = FALSE,
  #   height = 3.25
  # )

  # harborporpoise-grayseal
  save_plot(
    plot_expression = {
      a <- ecodata::plot_harborporpoise() +
        ggplot2::labs(x = NULL, y = NULL)

      b <- ecodata::plot_grayseal() +
        ggplot2::labs(y = NULL)

      combined <- ggpubr::ggarrange(
        a,
        b,
        ncol = 1,
        align = "v",
        common.legend = TRUE,
        legend = "bottom"
      )

      ggpubr::annotate_figure(
        combined,
        left = ggpubr::text_grob(
          "Estimated Bycatch (n)",
          rot = 90,
          vjust = 1,
          size = 12
        )
      )
    },
    indicator = "harborporpoise-grayseal",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    output_summary = FALSE,
    height = 5.5
  )

  # # narw-abundance
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_narw(varName = "adult", n = 10) +
  #       ggplot2::ggtitle("North Atlantic right whale abundance") +
  #       ggplot2::scale_x_continuous(limits = c(1980, 2025))
  #   },
  #   indicator = "narw-abundance",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   height = 2.75
  # )
  #
  # # narw calves
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_narw(varName = "calf", n = 10) +
  #       ggplot2::ggtitle("North Atlantic right whale calf abundance")
  #   },
  #   indicator = "NARW-calf-abundance",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   height = 2.75
  # )

  # narw abundance & calves
  save_plot(
    plot_expression = {
      a <- ecodata::plot_narw(varName = "adult", n = 10) +
        ggplot2::ggtitle("North Atlantic right whale abundance") +
        ggplot2::scale_x_continuous(limits = c(1980, 2025)) +
        ggplot2::labs(x = NULL, y = NULL)

      b <- ecodata::plot_narw(varName = "calf", n = 10) +
        ggplot2::ggtitle("North Atlantic right whale calf abundance") +
        ggplot2::labs(y = NULL)

      combined <- ggpubr::ggarrange(
        a,
        b,
        ncol = 1,
        align = "v",
        common.legend = TRUE,
        legend = "bottom"
      )

      ggpubr::annotate_figure(
        combined,
        left = ggpubr::text_grob(
          "Abundance (n)",
          rot = 90,
          vjust = 1,
          size = 12
        )
      )
    },
    indicator = "narw-abundance-calves",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    height = 5.5
  )

  # seals
  save_plot(
    plot_expression = {
      # for both reports, even though function calls NE
      ecodata::plot_seal_pups(report = "NewEngland") +
        ggplot2::theme(legend.position = 'bottom')
    },
    indicator = "seals",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    height = 4.25
  )

  # species dist
  save_plot(
    plot_expression = {
      a <- ecodata::plot_species_dist(varName = "along", n = 10)
      b <- ecodata::plot_species_dist(varName = "depth", n = 10)
      ggpubr::ggarrange(a, b, ncol = 1)
    },
    indicator = "species-dist",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    height = 3.75
  )

  # whale and dolphin dist shifts
  save_plot(
    plot_expression = {
      ecodata::plot_cetacean_dist() +
        ggplot2::ggtitle("Whale and Dolphin Distribution Shifts") +
        ggplot2::facet_wrap(~season, nrow = 1) +
        ggplot2::theme(legend.position = "bottom")
    },
    indicator = "protectedspp-dist-shifts",
    save_dir = out_dir,
    report = region,
    width = 7.5,
    output_summary = FALSE,
    height = 4.25
  )

  # forage shifts
  save_plot(
    plot_expression = {
      ecodata::plot_forage_index(varName = "cog", n = 10) +
        ggplot2::coord_cartesian(xlim = c(1982, NA))
    },
    indicator = "forageshifts",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    height = 3.75
  )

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

  # gsi
  save_plot(
    plot_expression = {
      ecodata::plot_gsi(varName = "westgsi", n = 10)
    },
    indicator = "GSI",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    height = 2.75
  )

  # # cold pool size
  # save_plot(
  #   plot_expression = {
  #     a <- ecodata::plot_cold_pool(varName = "cold_pool", n = 10)
  #     b <- ecodata::plot_cold_pool(varName = "extent", n = 10)
  #     ggpubr::ggarrange(a, b, nrow = 2)
  #   },
  #   indicator = "cold-pool-size",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   height = 4.25
  # )
  #
  # # cold pool timing
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_cold_pool(varName = "persistence", n = 10)
  #   },
  #   indicator = "cold-pool-time",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   height = 2.75
  # )

  # cold pool size, extent, and timing
  save_plot(
    plot_expression = {
      a <- ecodata::plot_cold_pool(varName = "cold_pool", n = 10) +
        ggplot2::labs(
          x = NULL
        )

      b <- ecodata::plot_cold_pool(varName = "extent", n = 10) +
        ggplot2::labs(
          x = NULL
        )

      c <- ecodata::plot_cold_pool(varName = "persistence", n = 10)

      ggpubr::ggarrange(
        a,
        b,
        c,
        nrow = 3,
        align = "v",
        common.legend = TRUE,
        legend = "bottom"
      )
    },
    indicator = "cold-pool-all",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    height = 7.5
  )

  # spawn timing
  save_plot(
    plot_expression = {
      ecodata::plot_spawn_timing(n = 10) +
        ggplot2::facet_wrap(~plt_var, ncol = 2, dir = "v")
    },
    indicator = "spawntiming",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    height = 4.25
  )

  # development speed
  # not used in 2026
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_wind_dev_speed() +
  #       ggplot2::theme(legend.position = 'bottom')
  #   },
  #   indicator = "wind_dev_speed",
  #   width = 6.5,
  #   height = 4.25
  # )

  # slopewater
  save_plot(
    plot_expression = {
      # for both reports, even though function calls NE
      ecodata::plot_slopewater(report = "NewEngland", n = 10)
    },
    indicator = "slopewater",
    save_dir = out_dir,
    report = region,
    width = 6,
    height = 2.75
  )

  # # small cope center of gravity
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_zooplankton_index(
  #       varName = 'Smallcopeall',
  #       plottype = 'cog',
  #       n = 10
  #     ) +
  #       ggplot2::ggtitle("Northeast U.S. Small Copepod Distribution") +
  #       ggplot2::ylab("Center of Gravity, km")
  #   },
  #   indicator = "smallcopeall-cog",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   height = 3.75
  # )
  #
  # # large cope center of gravity
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_zooplankton_index(
  #       varName = 'Lgcopeall',
  #       plottype = 'cog',
  #       n = 10
  #     ) +
  #       ggplot2::ggtitle("Northeast U.S. Large Copepod Distribution") +
  #       ggplot2::ylab("Center of Gravity, km")
  #   },
  #   indicator = "lgcopeall-cog",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   height = 3.75
  # )

  # small & large cope center of gravity
  save_plot(
    plot_expression = {
      a <- ecodata::plot_zooplankton_index(
        varName = "Smallcopeall",
        plottype = "cog",
        n = 10
      ) +
        ggplot2::ggtitle("Northeast U.S. Small Copepod Distribution") +
        ggplot2::labs(x = NULL, y = NULL)

      b <- ecodata::plot_zooplankton_index(
        varName = "Lgcopeall",
        plottype = "cog",
        n = 10
      ) +
        ggplot2::ggtitle("Northeast U.S. Large Copepod Distribution") +
        ggplot2::labs(y = NULL) +
        ggplot2::theme(
          strip.text.x = ggplot2::element_blank(),
          strip.background.x = ggplot2::element_blank()
        )

      combined <- ggpubr::ggarrange(
        a,
        b,
        ncol = 1,
        align = "v",
        common.legend = TRUE,
        legend = "bottom"
      )

      ggpubr::annotate_figure(
        combined,
        left = ggpubr::text_grob(
          "Center of Gravity, km",
          rot = 90,
          vjust = 1,
          size = 12
        )
      )
    },
    indicator = "sm-lg-cope-cog",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    height = 7.5
  )

  # # macrobenthos shifts
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_benthos_index(
  #       plottype = "cog",
  #       varName = "Macrobenthos",
  #       n = 10
  #     ) +
  #       ggplot2::ggtitle("Northeast U.S. Macrobenthos Distribution") +
  #       ggplot2::ylab("Center of Gravity, km") +
  #       ggplot2::theme(legend.position = 'bottom') +
  #       ggplot2::facet_grid(
  #         cols = ggplot2::vars(Season),
  #         rows = ggplot2::vars(Direction),
  #         scales = "free_y"
  #       )
  #   },
  #   indicator = "macrobenthosshifts",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   height = 3.75
  # )
  #
  # # megabenthos shifts
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_benthos_index(
  #       plottype = "cog",
  #       varName = "Megabenthos",
  #       n = 10
  #     ) +
  #       ggplot2::ggtitle("Northeast U.S. Megabenthos Distribution") +
  #       ggplot2::ylab("Center of Gravity, km") +
  #       ggplot2::facet_grid(
  #         cols = ggplot2::vars(Season),
  #         rows = ggplot2::vars(Direction),
  #         scales = "free_y"
  #       ) +
  #       ggplot2::theme(legend.position = 'bottom')
  #   },
  #   indicator = "megabenthosshifts",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   height = 3.75
  # )

  # macrobenthos & megabenthos shifts
  save_plot(
    plot_expression = {
      a <- ecodata::plot_benthos_index(
        plottype = "cog",
        varName = "Macrobenthos",
        n = 10
      ) +
        #   ggplot2::ggtitle("Northeast U.S. Macrobenthos Distribution") +
        ggplot2::labs(x = NULL, y = NULL) +
        ggplot2::facet_grid(
          cols = ggplot2::vars(Season),
          rows = ggplot2::vars(Direction),
          scales = "free_y"
        )

      b <- ecodata::plot_benthos_index(
        plottype = "cog",
        varName = "Megabenthos",
        n = 10
      ) +
        #   ggplot2::ggtitle("Northeast U.S. Megabenthos Distribution") +
        ggplot2::labs(y = NULL) +
        ggplot2::facet_grid(
          cols = ggplot2::vars(Season),
          rows = ggplot2::vars(Direction),
          scales = "free_y"
        ) +
        ggplot2::theme(
          strip.text.x = ggplot2::element_blank(),
          strip.background.x = ggplot2::element_blank()
        )

      combined <- ggpubr::ggarrange(
        a,
        b,
        ncol = 1,
        align = "v",
        common.legend = TRUE,
        legend = "bottom"
      )

      ggpubr::annotate_figure(
        combined,
        left = ggpubr::text_grob(
          "Center of Gravity, km",
          rot = 90,
          vjust = 1,
          size = 12
        )
      )
    },
    indicator = "benthosshifts",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    height = 7.5
  )

  # euphausiid center of gravity
  save_plot(
    plot_expression = {
      ecodata::plot_zooplankton_index(
        report = "MidAtlantic",
        varName = 'Euph',
        plottype = 'cog',
        n = 10
      ) +
        ggplot2::ggtitle("Northeast U.S. Euphausiid Distribution") +
        ggplot2::ylab("Center of Gravity, km") +
        #  ggplot2::theme(legend.position = 'bottom') +
        ggplot2::facet_grid(
          cols = ggplot2::vars(Season),
          rows = ggplot2::vars(Direction),
          scales = "free_y"
        )
    },
    indicator = "euph-cog",
    save_dir = out_dir,
    report = region,
    width = 6.5,
    height = 3.75
  )

  # Fuel price
  # save_plot(
  #   plot_expression = {
  #     ecodata::plot_fuel_price()
  #   },
  #   indicator = "fuel-price",
  #   save_dir = out_dir,
  #   report = region,
  #   width = 6.5,
  #   height = 2.75
  # )
}

# create_plots_both(region = "BothReports")
