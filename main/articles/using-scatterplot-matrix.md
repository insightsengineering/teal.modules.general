# Using scatterplot matrix

## `teal` application to use scatter plot matrix with various datasets types

This vignette will guide you through the four parts to create a `teal`
application using various types of datasets using the scatter plot
matrix module
[`tm_g_scatterplotmatrix()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplotmatrix.md):

1.  Load libraries
2.  Create data sets
3.  Create an `app` variable
4.  Run the app

### 1 - Load libraries

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`teal.modules.general`](https://insightsengineering.github.io/teal.modules.general/)`)`` ``# used to create the app`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`` ``# used to modify data sets`

### 2 - Create data sets

Inside this app 4 datasets will be used

1.  `ADSL` A wide data set with subject data
2.  `ADRS` A long data set with response data for subjects at different
    time points of the study
3.  `ADTTE` A long data set with time to event data
4.  `ADLB` A long data set with lab measurements for each subject

\
`data`` ``<-`` ``teal_data``(``)`\
`data`` ``<-`` `[`within`](https://rdrr.io/r/base/with.html)`(``data``, ``{`\
`  ``ADSL`` ``<-`` ``teal.data``::`[`rADSL`](https://rdrr.io/pkg/teal.data/man/random_cdisc_data.html)` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`    `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(``TRTDUR ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`as.numeric`](https://rdrr.io/r/base/numeric.html)`(``TRTEDTM`` ``-`` ``TRTSDTM``)``, ``1``)``)`\
`  ``ADRS`` ``<-`` ``teal.data``::`[`rADRS`](https://rdrr.io/pkg/teal.data/man/random_cdisc_data.html)\
`  ``ADTTE`` ``<-`` ``teal.data``::`[`rADTTE`](https://rdrr.io/pkg/teal.data/man/random_cdisc_data.html)\
`  ``ADLB`` ``<-`` ``teal.data``::`[`rADLB`](https://rdrr.io/pkg/teal.data/man/random_cdisc_data.html)` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`    `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(``CHGC ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(`[`case_when`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)`(`\
`      ``CHG`` ``<`` ``1`` ``~`` ``"N"``,`\
`      ``CHG`` ``>`` ``1`` ``~`` ``"P"``,`\
`      ``TRUE`` ``~`` ``"-"`\
`    ``)``)``)`\
`}``)`\
`join_keys``(``data``)`` ``<-`` ``default_cdisc_join_keys``[`[`names`](https://rdrr.io/r/base/names.html)`(``data``)``]`

### 3 - Create an `app` variable

This is the most important section. We will use the
[`teal::init()`](https://rdrr.io/pkg/teal/man/init.html) function to
create an app. The data will be handed over using
[`teal.data::teal_data()`](https://rdrr.io/pkg/teal.data/man/teal_data.html).
The app itself will be constructed by multiple calls of
[`tm_g_scatterplotmatrix()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplotmatrix.md)
using different combinations of data sets.

\
`# configuration for the single wide dataset`\
`mod1`` ``<-`` `[`tm_g_scatterplotmatrix`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplotmatrix.md)`(`\
`  label ``=`` ``"Single wide dataset"``,`\
`  variables ``=`` ``picks``(`\
`    ``datasets``(``"ADSL"``)``,`\
`    ``variables``(`\
`      selected ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"RACE"``, ``"SEX"``, ``"BMRKR1"``, ``"BMRKR2"``)``,`\
`      multiple ``=`` ``TRUE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the one long datasets`\
`mod2`` ``<-`` `[`tm_g_scatterplotmatrix`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplotmatrix.md)`(`\
`  ``"One long dataset"``,`\
`  variables ``=`` ``picks``(`\
`    ``datasets``(``"ADTTE"``, ``"ADTTE"``)``,`\
`    ``variables``(`\
`      `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"BMRKR1"``, ``"BMRKR2"``)``,`\
`      `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"BMRKR1"``, ``"BMRKR2"``)``,`\
`      multiple ``=`` ``TRUE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the two long datasets`\
`mod3`` ``<-`` `[`tm_g_scatterplotmatrix`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplotmatrix.md)`(`\
`  label ``=`` ``"Two long datasets"``,`\
`  variables ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    ``picks``(`\
`      ``datasets``(``"ADRS"``)``,`\
`      ``variables``(`\
`        selected ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"AVALC"``)``,`\
`        multiple ``=`` ``TRUE`\
`      ``)`\
`    ``)``,`\
`    ``picks``(`\
`      ``datasets``(``"ADTTE"``)``,`\
`      ``variables``(`\
`        selected ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"CNSR"``)``,`\
`        multiple ``=`` ``TRUE`\
`      ``)`\
`    ``)`\
`  ``)`\
`)`\
\
`# initialize the app`\
`app`` ``<-`` ``init``(`\
`  data ``=`` ``data``,`\
`  modules ``=`` ``modules``(`\
`    ``modules``(`\
`      label ``=`` ``"Scatterplot matrix"``,`\
`      ``mod1``,`\
`      ``mod2``,`\
`      ``mod3`\
`    ``)`\
`  ``)`\
`)`

### 4 - Run the app

A simple
[`shiny::shinyApp()`](https://rdrr.io/pkg/shiny/man/shinyApp.html) call
will let you run the app. Note that app is only displayed when running
this code inside an `R` session.

\
`shinyApp``(``app``$``ui``, ``app``$``server``, options ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``height ``=`` ``1024``, width ``=`` ``1024``)``)`

### 5 - Try it out in Shinylive

[Open in
Shinylive](https://shinylive.io/r/app/#code=NobwRAdghgtgpmAXGKAHVA6ASmANGAYwHsIAXOMpMAGwEsAjAJykYE8AKcqajGIgEwCu1OAGcMAcwpxm1AJQACAMQLBouPwWkiCgozhRyWgBZwFaVAB0IdJiw79U1Vo0Uq1GrTr79aAM1YFfkMoBXVSUWtg0lCAHgBaLQNqAH1oqHY5KJCFBIUAd1pSY1oIdnTcBRBrBQUAQQARAGUAGVzErh50xERGRtaFAFIAPkGa2oUYQRjydgAVLDmGgFUsBQBeBUYiQQh+dihxCEF4RloCecWAUQa5gFkFRIW5ptu7uUqARjksiFrGrBNdpJbgYbq9AFNcaNOZzK7AzpgkI9Pq3OHQhotABCCOSSJiKMa2KGo3GtSmMzg7AAwgAJADi1I25nEfigBG0jHYBEOcBS+VMZTJEzp9NyCk+CgAfgpLGAAHJy3DC2qihTDCXS2VgAAKSpVCgWy3hMrl8Tlwp+vwAvr8AFZEUopADWcFYonKIUUeX4cDZwlIKQIvlEBBSDqdrvdwGg8A96TkAF1rCpiBA-LQJIJmKRaCQFH4iIwTGZRKUJCICrRfUEQuFrD5JXlSDAUhIUqHDORGE4iC3DGcAB7scbUKD0ODUZlyprlyuFGvpet4cYANxYtHHIlEzNQ52dHuFS7gERHYH6LTlH2F67OW7EI7+E1q6hEHM8mwucrq9KuSu1WB1NSf54NqTRXAAGv+cpYncWAANJYJ80FgLBCFYAATFeypPs+UzULmThmJsRp-rhCi-LUvy-CmugkBmWY5nmfyFsWxRmCQZjUCQEi1jE4SRBAPgYQirbtp2pDdr2-akEOj61HKADyEBcTxfG8qQ+pPrem70Nuu77oe5HHqe35oiBlRmbCIHXuROn3kZz61F+54AGp1JeoEwXBiHIV5qE+Zh2EGi5dTuZ5lkBehfmRWhiFYWAtlOZMAa0ERzKkZa4zUdYtFpgx2aGMxBZFiWWj5Do3EQLxJmCT4ADMolth2PKSTI0kwAOtDDqO46TtOYBzBVChVTVdYnpEK7aRuDnMnQoikPJEx7gQB5Lc+tVnpCwXkbU9l6Q+BovpOcDvpon5beFKFhR51I7cl5KpelJFYMaBqURMSXLYZ60TJtVnoolOHJft26-c+r6neQ526JdHkodS8pNFg90PfhhGVi9b27RRWVPjlEC0aURSbnQABeZjseY6DWBYwLE4t4zpMyFTjD4whiMy7Ng8K3OHTjY4TlOmwzq1UncaQkxdYOWnJY2wNOcJCt4QI9V41R1i-KIJQQKwdToAc6AACSCLQlQWEb6iMKuMiVEQqC5iQO6bPNi2mJmxiS5snwAAwYQALJUC7FMyvsBz8YDWomQA)
