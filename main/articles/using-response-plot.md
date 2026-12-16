# Using response plot

## `teal` application to use response plot with various datasets types

This vignette will guide you through the four parts to create a `teal`
application using various types of datasets using the response plot
module
[`tm_g_response()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_response.md):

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
[`tm_g_response()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_response.md)
using different combinations of data sets.

\
`# configuration for the single wide dataset`\
`mod1`` ``<-`` `[`tm_g_response`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_response.md)`(`\
`  label ``=`` ``"Single wide dataset"``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR2"``, ``"ITTFL"``, ``"BEP01FL"``)``,`\
`      selected ``=`` ``"BMRKR2"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"COUNTRY"``, ``"ARMCD"``, ``"STRATA1"``)``,`\
`      selected ``=`` ``"ARMCD"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the two wide datasets`\
`mod2`` ``<-`` `[`tm_g_response`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_response.md)`(`\
`  label ``=`` ``"Two wide datasets"``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR2"``, ``"ITTFL"``, ``"BEP01FL"``)``,`\
`      selected ``=`` ``"BMRKR2"``,`\
`      multiple ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"COUNTRY"``, ``"RACE"``, ``"STRATA1"``, ``"ARMCD"``)``,`\
`      selected ``=`` ``"ARMCD"``,`\
`      multiple ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the multiple long datasets`\
`mod3`` ``<-`` `[`tm_g_response`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_response.md)`(`\
`  label ``=`` ``"Multiple long datasets"``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR2"``, ``"ITTFL"``, ``"BEP01FL"``)``,`\
`      selected ``=`` ``"BMRKR2"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVALC"``, ``"ITTFL"``, ``"BEP01FL"``)``,`\
`      selected ``=`` ``"AVALC"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  row_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"SEX"``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  col_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the wide and long dataset`\
`mod4`` ``<-`` `[`tm_g_response`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_response.md)`(`\
`  label ``=`` ``"Wide and long dataset"``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR2"``, ``"ITTFL"``, ``"BEP01FL"``)``,`\
`      selected ``=`` ``"BMRKR2"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"ARMCD"``, ``"BMRKR1"``, ``"BMRKR2"``, ``"BEP01FL"``)``,`\
`      selected ``=`` ``"ARMCD"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the same long datasets (same subsets)`\
`mod5`` ``<-`` `[`tm_g_response`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_response.md)`(`\
`  label ``=`` ``"Same long datasets (same subsets)"``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR2"``, ``"AVALC"``, ``"BEP01FL"``)``,`\
`      selected ``=`` ``"AVALC"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``TRUE`\
`    ``)`\
`  ``)``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVALC"``, ``"AGE"``, ``"SEX"``, ``"ARMCD"``, ``"STRATA1"``)``,`\
`      selected ``=`` ``"ARMCD"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  row_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"PARAMCD"``,`\
`      selected ``=`` ``"PARAMCD"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  col_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"AVISIT"``,`\
`      selected ``=`` ``"AVISIT"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the same long datasets (different subsets)`\
`mod6`` ``<-`` `[`tm_g_response`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_response.md)`(`\
`  label ``=`` ``"Same long datasets (different subsets)"``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"BMRKR2"``,`\
`      selected ``=`` ``"BMRKR2"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``TRUE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVISIT"``, ``"PARAMCD"``, ``"BEP01FL"``)``,`\
`      selected ``=`` ``"AVISIT"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``TRUE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  row_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"ARMCD"``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``TRUE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  col_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"ARMCD"``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``TRUE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)`\
`)`\
\
`# initialize the app`\
`app`` ``<-`` ``init``(`\
`  data ``=`` ``data``,`\
`  modules ``=`` ``modules``(`\
`    ``modules``(`\
`      label ``=`` ``"Response plot"``,`\
`      ``mod1``,`\
`      ``mod2``,`\
`      ``mod3``,`\
`      ``mod4``,`\
`      ``mod5``,`\
`      ``mod6`\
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
Shinylive](https://shinylive.io/r/app/#code=NobwRAdghgtgpmAXGKAHVA6ASmANGAYwHsIAXOMpMAGwEsAjAJykYE8AKcqajGIgEwCu1OAGcMAcwpxm1AJQACAMQLBouPwWkiCgozhRyWgBZwFaVAB0IdJiw79U1Vo0Uq1GrTr79aAM1YFfkMoBXVSUWtg0lCAHgBaLQNqAH1oqHY5KJCFBIUAd1pSY1oIdnTcBRBrBQUAQQARAGUAGVzErh50xERGRtaFAFIAPkGa2oUYQRjydgAVLDmGgFUsBQBeBUYiQQh+dihxCEF4RloCecWAUQa5gFkFRIW5ptu7uUqARjksiFrGrBNdpJbgYbq9AFNcaNOZzK7AzpgkI9Pq3OHQhotABCCOSSJiKMa2KGo3GtSmMzg7AAwgAJADi1I25nEfigBG0jHYBEOcBS+VMZTJEzp9NyCk+CgAfgpLGAAHJy3DC2qihTDCXS2VgAAKSpVCgWy3hMrl8Tlwp+vwAvr8AFZEUopADWcFYonKIUUeX4cDZwlIKQIvlEBBSDqdrvdwGg8A96TkAF1rCpiBA-LQJIJmKRaCQFH4iIwTGZRKUJCICrRfUEQuFrD5JXlSDAUhIUvpRKgSOp2ONqFB6HBqMy5U1y5XCjX0vW8ONO92IOpmYjUOdnaIemuCBu+38Jqv15vEDO4BE9xMJgRjI6CGJR2B+i19fvL+oRBzPJs5U+La+FB8wqHjux4AG4sLQg4iB6BrXre96bBccpYncWAANJYAATEq2oAJKwgAYs+eDaliVw6gADJ8RFyoB-61O+cCfpo35gCh6FYS+l7kgGtBOGYmwEXULRNFcyr0QWtAAB5fgoQkiVclrjHRtRSSueLbhuW5HheB4aUePSnuesE3ucCHar+c4SYxzEPpZlriZewFaYg4FnFBYi6ZecFmaIzJIWAokABo4XKWB1NSikkXK1IAPLLPKCwAJqhY+WB3NSDSpU0Cx1HMdSfLRjncTZ5AsRZ6WZVx3FTNQub8cy8micVl4ZjJ5VNYp-6-LUvy-CmugkBmWY5nmfyFsWxRmKQ+Q6FOZhGZEEA+JhCKtu2C49lS-aDsOD5zLNVbTnWZ6RFZtSbUuAkgjwmnHndXk3Rgd2GSdxkST5d5+axlktRMpWyT+zTEQ5QH6SBPRuZB9DQY9tSfeZAXsRh2HRWA+FzDRaNkZR1HESpJXDkxZUPsjnHnTVvENYJwmiUp+4E2pmzOfdOlg6CL0nm9MEfaZX12cD1VvkTtk-YLYCg-+LOQxBHk89xuh84jfaBVcIVo3FCXJal4WRdluX5YVaN1JVWVgATwsfiTP2m0LEy1fVlY0wp9O9dY-UQKmQ2ZtmhhjQWRYlpMVOVtQJASLWMThEtPgAMxrW2HZiIuvY7UOI6sXcIdmGHEAR4t1WXcuzPgy5D3s7dBlc1Hp1w4r8HfRZmJYnbDEi9bTfYn+l4W09nNQ3LdcI43SOoSjqUY1jlTIeRVFY73bdW4DbFj+Tf08XVfFO3JtNiQabWyZ1ktOaXYHcIInk9QBxVM33Vfl1Lp+vTX70K8PAuAq3YTt8vkLdxMvdpauVljDTyJkG7+RVnUAAasJakE9CLEWnmxWeeMioGgBuVH8sCWjwIppeB2W9rqdXXpJdqjVd7Hz0hzKu4FqAXw9FfAm2x8gpDZHeUg6kaEQ0QA-E+3CXKLSHkrRuQNWhf0wQLcREtup-SAQPUB8tuLv1YsFCRP9yrymWC0FopDCHUx3i7bqylirEFSOws8XDK48L4dQ6xgjubCIgWLaRpDJEuJBrIiuz1aEgNhuA3ykCxxq1SprRKWAUrmzcRo5kWidF6OzhQoxPdlLu2sANNMw1fa5nzBNIO81zB7AULnfOb0GwCAACwJw2snLaukBzpwfAAdWrGYKARSSmR15KQQutSrpWJ8TYtmj8BHHiEQE-mYsu74P+jEqZLcZE9zkU-YB7lFFOMCYhFWZNUbIMnkg0iqD57RKXlgleHFdkGn0dvEh+9pKH0oV4kZ9iz70MviY8Yt8gG2NqEA8ZvNnFN1cRguZQLPFLO8f3PxYCAWbN0FA222NV5G2QTs1KOM574xOcTX+iKEmbwMbciSB8OqPJSQzNJEAMnexGn7XJgcpphFgDncOXTo4KHYKIZlYRBD0Gjr8HwABWapScux1LTntVR3LOmLQ5Vy+APK+WnSyBTIu11vnDP4S85+3SlHeRER-KEMzF44rOX-RZADlmjJlms-xsLJnwuQqvXZFkcF4NRUcrFILTl2TdV-a5xDd6kJJcyI0XVyW9RvgMzmPy748P+W-A1YtP7Gu-j65NRqqG-JWQou1ibAUBRgXA1KdR6RRWQWo42eLtQ5XCobdB1lQU-jxVcxJztmp3PIe28NACPn7hYWw9kliS7Wt4ZquxgyHEvz1VeJNTcU3YtFvOzNTytWTrPramF+a4Vyh1CbOoGUzaLo7ru-dh7-VtsMR24l9zSXJN7QzUxRBzFDs4SO7VY6QKPT+Y4iZ5kgYLu9aaw1-9I2Qt8Zumd8M53YNwk0fC6j02urgwh1NAaknXoViG7trsAKUupemH2o16WTVMEyhVMruYct8H4PwMgKCcNELy-l5T+AADYRVqvqbtDONbpWstleUfwdH9BkEVSx1VfTi5xrLuO7No6E3KJg4+ZuiHgPzNA9fcDPDc1bqU4Cp1Fy1NLsM+PNDl6iVYdvaGrAxos0ydeQwzIfbVLRvvnJhzOro4bIdUDaZx7f6qYtWB5566bXQzzfpuFhboEobmKlPd4Vz3Y09Q2hW7jkPwfi+ZglNyg2dtkmG+z8jz7vMffOIgrCLFvs85+3c2mp26p8-+lT-mgMmdaws4rOboVQfrtFlWlbkG63LRVZLC803qYUHE3RrbcuBoUsG6zmwiuronVCt5jCXODRfRwtzQyv0NbGb++1LWiQLIC2aoL3XR26b6yox1qt1bDYiqN5t43LuxO0bNiS6Hu1La7YaWzPaQtro205ph+HPYKFKEUSCdAABe00yMWGsBYYEsPSC6XSMyCo4wfDCHMgTyL5IBCE76w0yV2osBSbME4IgPS0MCE+HogQmFWf8FjhzipHPBUc7Y7hvq1hRAlAgKwOo6ADjoAACSCFoJUCw0v1CMFAjISoRBUA5KXMyOgogsemEzMYGrnwKKYR50dYozITdm5+GAa0iYgA)
