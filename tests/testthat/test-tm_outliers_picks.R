describe("input validation test for module tm_outliers.picks", {
  it("returns a warning if argument has not the expected attribute", {
    expect_warning(
      {
        tm_outliers(
          outlier_var = teal.picks::picks(
            datasets("CO2", "CO2"),
            teal.picks::variables(c("conc", "uptake"), "uptake", multiple = TRUE)
          ),
          categorical_var = teal.picks::picks(
            datasets("CO2", "CO2"),
            teal.picks::variables(c("Plant", "Type", "Treatment"), "Plant")
          )
        )
      },
      "accepts only a single variable selection"
    )
  })

  it("throws an error if label is not of the expected type", {
    expect_error(
      {
        tm_outliers(
          outlier_var = teal.picks::picks(
            datasets("CO2", "CO2"),
            teal.picks::variables(c("conc", "uptake"), "uptake", multiple = TRUE)
          ),
          categorical_var = teal.picks::picks(
            datasets("CO2", "CO2"),
            teal.picks::variables(c("Plant", "Type", "Treatment"), "Plant")
          ),
          label = -1
        )
      },
      "Assertion on 'label' failed"
    )
  })

  it("throws an error if outlier_var is not of the expected type", {
    expect_error(
      tm_outliers.picks(outlier_var = list()),
      "Assertion on 'outlier_var' failed"
    )
  })

  it("throws an error if categorical_var is not of the expected type", {
    expect_error(
      tm_outliers(categorical_var = list()),
      "Assertion on 'categorical_var' failed"
    )
  })

  it("throws an error if ggtheme has an invalid value", {
    expect_error(
      tm_outliers(ggtheme = "unsupported"),
      "'arg' should be one of"
    )
  })

  it("throws an error if ggplot2_args is not of the expected type", {
    expect_error(
      tm_outliers(ggplot2_args = list("not a ggplot2_args")),
      "Assertion on 'ggplot2_args' failed"
    )
  })

  it("throws an error if the assumption is not valid for argument 'ggplot2_args'", {
    expect_error(
      tm_outliers(ggplot2_args = list(unsupported = teal.widgets::ggplot2_args())),
      "Assertion on 'names\\(ggplot2_args\\)' failed"
    )
  })

  it("throws an error if plot_height is not of the expected length", {
    expect_error(
      tm_outliers(plot_height = 600),
      "Assertion on 'plot_height' failed"
    )
  })

  it("throws an error if the assumption is not valid for argument 'plot_height' min values", {
    expect_error(
      tm_outliers(plot_height = c(100, 200, 2000)),
      "Assertion on 'plot_height' failed"
    )
  })

  it("throws an error if the assumption is not valid for argument 'plot_height' max values", {
    expect_error(
      tm_outliers(plot_height = c(3000, 200, 2000)),
      "Assertion on 'plot_height' failed"
    )
  })

  it("throws an error if plot_width is not of the expected length", {
    expect_error(
      tm_outliers(plot_width = 600),
      "Assertion on 'plot_width' failed"
    )
  })

  it("throws an error if the assumption is not valid for argument 'plot_width' min values", {
    expect_error(
      tm_outliers(plot_width = c(100, 200, 2000)),
      "Assertion on 'plot_width' failed"
    )
  })

  it("throws an error if the assumption is not valid for argument 'plot_width' max values", {
    expect_error(
      tm_outliers(plot_width = c(3000, 200, 2000)),
      "Assertion on 'plot_width' failed"
    )
  })

  it("throws an error if pre_output is not of the expected type", {
    expect_error(
      tm_outliers(pre_output = "not a tag"),
      "Assertion on 'pre_output' failed"
    )
  })

  it("throws an error if post_output is not of the expected type", {
    expect_error(
      tm_outliers(post_output = "not a tag"),
      "Assertion on 'post_output' failed"
    )
  })

  it("throws an error if the assumption is not valid for argument 'decorators'", {
    expect_error(
      tm_outliers(decorators = list(unsupported = teal::teal_transform_module())),
      "Assertion on 'decorators' failed"
    )
  })
})

describe("ui test for tm_outliers_picks", {
  it("creates an UI of the expected type", {
    mod <- tm_outliers()
    ui_mod <- do.call(mod$ui, c(mod$ui_args, id = "test"))
    expect_s3_class(ui_mod, "shiny.tag.list")
  })
})

describe("testServer for tm_outliers_picks", {
  data <- teal_data()
  data <- within(data, {
    ADSL <- teal.data::rADSL
  })
  join_keys(data) <- default_cdisc_join_keys[names(data)]

  it("returns output with valid inputs", {
    mod <- tm_outliers(
      outlier_var = teal.picks::picks(
        teal.picks::datasets("ADSL", "ADSL"),
        teal.picks::variables(c("AGE", "BMRKR1"), "AGE")
      ),
      categorical_var = teal.picks::picks(
        teal.picks::datasets("ADSL", "ADSL"),
        teal.picks::variables(c("SEX", "RACE"), "SEX")
      )
    )

    shiny::testServer(
      mod$server,
      args = c(
        mod$server_args,
        id = "test",
        data = shiny::reactive(data)
      ),
      expr = {
        session$setInputs(
          "method" = "IQR",
          "iqr_slider" = 1.5,
          "boxplot_alts" = "Box plot",
          "tabs" = "Boxplot",
          "split_outliers" = FALSE,
          "order_by_outlier" = FALSE,
          "ggtheme" = "gray"
        )
        session$flushReact()
        result <- validated_q()
        expect_s4_class(result, "teal_data")
        expect_true("ADSL" %in% names(result))
      }
    )
  })

    it("returns output with valid inputs", {
    mod <- tm_outliers(
      outlier_var = teal.picks::picks(
        teal.picks::datasets("ADSL", "ADSL"),
        teal.picks::variables(c("AGE", "BMRKR1"), "AGE")
      ),
      categorical_var = teal.picks::picks(
        teal.picks::datasets("ADSL", "ADSL"),
        teal.picks::variables(c("SEX", "RACE"), "SEX")
      )
    )

    shiny::testServer(
      mod$server,
      args = c(
        mod$server_args,
        id = "test",
        data = shiny::reactive(data)
      ),
      expr = {
        session$setInputs(
          "method" = "IQR",
          "iqr_slider" = 1.5,
          "boxplot_alts" = "Box plot",
          "tabs" = "Boxplot",
          "split_outliers" = FALSE,
          "order_by_outlier" = FALSE,
          "ggtheme" = "gray"
        )
        session$flushReact()
        result <- validated_q()
        expect_s4_class(result, "teal_data")
        expect_true("ADSL" %in% names(result))
      }
    )
  })

  it("returns output with null categorical var", {
    mod <- tm_outliers(
      outlier_var = teal.picks::picks(
        teal.picks::datasets("ADSL", "ADSL"),
        teal.picks::variables(c("AGE", "BMRKR1"), "AGE")
      ),
      categorical_var = NULL
    )

    shiny::testServer(
      mod$server,
      args = c(
        mod$server_args,
        id = "test",
        data = shiny::reactive(data)
      ),
      expr = {
        session$setInputs(
          "method" = "Z-score",
          "zscore_slider" = 1.5,
          "boxplot_alts" = "Box plot",
          "tabs" = "Boxplot",
          "split_outliers" = FALSE,
          "order_by_outlier" = FALSE,
          "ggtheme" = "gray"
        )
        session$flushReact()
        result <- validated_q()
        expect_s4_class(result, "teal_data")
        expect_true("ADSL" %in% names(result))
      }
    )
  })

  it("returns output ordering by outliers with Percentile Method", {
    mod <- tm_outliers(
      outlier_var = teal.picks::picks(
        teal.picks::datasets("ADSL", "ADSL"),
        teal.picks::variables(c("AGE", "BMRKR1"), "AGE")
      ),
      categorical_var = teal.picks::picks(
        teal.picks::datasets("ADSL", "ADSL"),
        teal.picks::variables(c("SEX", "RACE"), "SEX")
      )
    )

    shiny::testServer(
      mod$server,
      args = c(
        mod$server_args,
        id = "test",
        data = shiny::reactive(data)
      ),
      expr = {
        session$setInputs(
          "method" = "Percentile",
          "percentile_slider" = 0.01,
          "boxplot_alts" = "Box plot",
          "tabs" = "Boxplot",
          "split_outliers" = FALSE,
          "order_by_outlier" = TRUE,
          "ggtheme" = "gray"
        )
        session$flushReact()
        result <- validated_q()
        expect_s4_class(result, "teal_data")
        expect_true("ADSL" %in% names(result))
      }
    )
  })
})
