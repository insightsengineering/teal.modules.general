# Using scatterplot

## `teal` application to use scatter plot with various datasets types

This vignette will guide you through the four parts to create a `teal`
application using various types of datasets using the scatter plot
module
[`tm_g_scatterplot()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplot.md):

1.  Load libraries
2.  Create data sets
3.  Create an `app` variable
4.  Run the app

### 1 - Load libraries

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`teal.modules.general`](https://insightsengineering.github.io/teal.modules.general/)`)`` ``# used to create the app`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`` ``# used to modify data sets`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggpmisc`](https://docs.r4photobiology.info/ggpmisc/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggExtra`](https://github.com/daattali/ggExtra)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`colourpicker`](https://github.com/daattali/colourpicker)`)`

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
[`tm_g_scatterplot()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplot.md)
using different combinations of data sets.

\
`# configuration for the single wide datasets`\
`mod1`` ``<-`` `[`tm_g_scatterplot`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplot.md)`(`\
`  label ``=`` ``"Single wide dataset"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"BMRKR1"``, ``"BMRKR2"``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"BMRKR1"``, ``"BMRKR2"``)``,`\
`      selected ``=`` ``"BMRKR1"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  color_by ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"RACE"``, ``"SEX"``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the two wide datasets`\
`mod2`` ``<-`` `[`tm_g_scatterplot`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplot.md)`(`\
`  label ``=`` ``"Two wide datasets"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR1"``, ``"BMRKR2"``)``,`\
`      selected ``=`` ``"BMRKR1"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"SEX"``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  color_by ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"COUNTRY"``, ``"AGE"``, ``"RACE"``)``,`\
`      selected ``=`` ``"COUNTRY"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the different long datasets`\
`mod3`` ``<-`` `[`tm_g_scatterplot`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplot.md)`(`\
`  label ``=`` ``"Different long datasets"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADTTE"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  color_by ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"SEX"``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the wide and long datasets`\
`mod4`` ``<-`` `[`tm_g_scatterplot`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplot.md)`(`\
`  label ``=`` ``"Wide and long datasets"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"AGE"``, ``"BMRKR1"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"AVAL"``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``FALSE``,`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  color_by ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"AGE"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)`\
`)`\
\
`# configuration for the same long datasets (same subsets)`\
`mod5`` ``<-`` `[`tm_g_scatterplot`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplot.md)`(`\
`  label ``=`` ``"Same long datasets (same subsets)"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"BMRKR1"``, ``"BMRKR2"``)``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"BMRKR1"``, ``"BMRKR2"``)``,`\
`      selected ``=`` ``"BMRKR1"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  color_by ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"SEX"``, ``"RACE"``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the same long datasets (different subsets)`\
`mod6`` ``<-`` `[`tm_g_scatterplot`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_scatterplot.md)`(`\
`  label ``=`` ``"Same long datasets (different subsets)"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"AVAL"``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``TRUE`\
`    ``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"AVAL"``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``TRUE`\
`    ``)`\
`  ``)``,`\
`  color_by ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"RACE"``, ``"SEX"``)``,`\
`      selected ``=`` ``"SEX"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# initialize the app`\
`app`` ``<-`` ``init``(`\
`  data ``=`` ``data``,`\
`  modules ``=`` ``modules``(`\
`    ``modules``(`\
`      label ``=`` ``"Scatterplot"``,`\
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
Shinylive](https://shinylive.io/r/app/#code=NobwRAdghgtgpmAXGKAHVA6ASmANGAYwHsIAXOMpMAGwEsAjAJykYE8AKcqajGIgEwCu1OAGcMAcwpxm1AJQACAMQLBouPwWkiCgozhRyWgBZwFaVAB0IdJiw79U1Vo0Uq1GrTr79aAM1YFfkMoBXVSUWtbZjZ2CQlUGFpRAjkohhiOeIBRAA9SZjSbDPt2YmoiQUZUWgIAaxki4NJQgB4AWi0DagB9Zqh2JpCFDoUAd1pSY1oIdn7cBRBrBQUAQQARAGUAGRHOrh5+xERGDZ2FAFIAPgvllYUYQRbydgAVLFf1gFUsBQBeBSMSoQfjsKDiCCCeCMWpvD7ZdavACyCk671em0RSLkCwAjHIiisNlhNnsutwMEcTsTNncNq9XtkyQdKSFjqdEYy6ettgAhZndVktdkbPmXG53FaPZ5wdgAYQAEgBxOX-cziPxQAjaRhlcFwHpjUyzSX3RVKkYKXEKAB+CksYAAcg7cKaVuaFFcrbb7WAAAout0Kd5fJl2h3tB2mglFAC+RQAVkQZj0GqxRHMQopRvw4JrhKQegRfCkekmU2nRMBoPAM-05ABdawqYgQPy0CRVQy0EgKPxERgmMyiGYSETjWi5oIhcKRCA+a2jUgwHoSHopQzkaoVUjsO7UKD0ODUNUOzaj8cTKf9cKBiArXJqlk1eqiY4vuoZ03P2qf443uAIj3e97hWAhjGTAgxFPMAzm2O9QJWdQRG1TwAQdOCoxAlYcW-QUPzfRAADcWFoQ8RC-bD7nAyDoIBAg91gpVshdX1eSRLAAGksFxViHXYrisAAJgdXCqKQ484FQzR0KYli8CDR5qFIWgnDMAEADFVm2TZsldcS+1oXI0IULSdJYqjCQUMSVkCAEf1fd9f0o0CHL-RAAKAoMaNqOjfUwhSDOQqTyBk-ytngsBo301z8Oc44SJhcixGAxDdAg3zRDVBiMOYviwAE7jeLwNiOO4kSwBsxDgukmDCp4hDEKUlS1LVMzdJixD22MsL2os0CrKq8oBx6eg7PJHgCKc19UvuNzCM8lzEJ8qCstkgLOtAmrQpggLorwikpuI0jkqW0CVr8nKwCwVY5XkhYz2yAANUTNvubaTMdL5tm2N6pQLVTxwBEM9KDbqTL66M7iKIpm10Eh207ZgVN7ftBymMxSDGHQrzMRbrB8ITmRXNcN1ILcnCIXd90PY8YNebGJ2vGdAMiQKHyfOLHMQAjZpWeb-xZryDIutbwp2Rqtsk2r1oirCBregXjqS+gKL56iMtW7LGPq4qHoKsrhNeoMPrC-jDb1xSAdazTtI6sGjIhu3+vuQbOvGpXeYOyb4o8oWzo12ixYwuX2eq6WdtliWossxWufcxKyNVlLvM1y7GNWPKSsel7Kr+sII5M3L7qt5TAfU0znfz8HeudqGQKGogKkYUaPfjwivaopXFvVsC0+D2DQ-z03dtD-au-bhKTuTgO+6D7WHTlAB5L5HXeABNfLM-u30bru42gsLs2wGX1eN8l+5mvLtqq4dnqb-M+ucOsWGIBbBGOy7FH7zRocgn8PwMgKCkAUBUCAEhpwtFnATAQABmYmq51wEE3DISm1MQIHiPCeWS6wAFALIKAkgED8Zh0fPZSePNnLq27v7Xu6V56yxJPLV2cdDq+0TqdOhosnyTnTBHY4cAiIyFYFMUcgxh5H12gANW0hff6ZcbaV3MtXR2tdH6WWhu7TmbDuad1ijo9yPdU4MPCgyeS499E+25hwmeXD+48P4HwlCpABFCLYKI8B4iTaSPWjIyK+cr6KL6io++tt1EK29hgI6JFqCCBSm7O4w0W5jW0VY9yei5oUKMSLexUd-HeOcUXQe0cLGZIMYRGxatjGZQXnJfKulc5VSloU4+285EPGtkDJR9sDI1wfrpJ+1kX7WDhq2RGX8ew-wHH-XG5gQSEPAZA-UEQYH8AACwINJsg8mqCdyzUwXTWSAB1ScZgoDzLAcQ-2jUyETSib7DJ-Msm0OqVrPJ7SR7vJjhEie5Sp4qyqTkkxV0GlbyzvrXW+VT5rywJvPOBSQpFLaWHUCgSunBLvk7cJrtNF3Dbn8yhM1IlHWyWlbhss+QfJ8eFSl3yWHEvYdPQFZLcn+T8VSlp0jZEosvp0iuGLY4MusdwOJGYEkgSSa3VJ9zdFUKFYYl5QKalfIkZyr5pSnkEsqSnJVbzdCMVBdnOpRq9470XivGFcKmnvWpV9H6AS+X9NBr01RTqNV3OiSK+J0NhkQFGR-JG3ZUbTIxmEWAZhLlLNnAodgohw1hEEPQWcRQfAAFZNlIJQduKm+zabYN9JseNkbFoxrjfABNSbWZpFIdKo6jyPW+1JctVlIcmE8okmq8Kbb3VK21bPehyr9UYXZUayFo7DYVWtR2xFrSR0OoUei2+LrQndJds-BuWjyEEvrTQqBrM7EmNbbSdtBdO1HuYThVhaSKlMp1Sy4FGc52lUEnrZ95UD5pU+W+hqJ60X8qXWlPpYSBkaI3YkpuI0UlbuvdNT81Dnl7uFvewd56T1ftQz2ihfaD2Dqusi-Whr9amo-eHTtdrfqlxaou5RmK1EgYGj6iAr935tk-sjSZfYQ2mDDeW4t-sY2+D8IA-QBDRCJuTasgAbBmsmFM9k0ywTBQtvGiFRtZgJvBImQFicrREatnVbmezlb8mDftEP9vJTS3kHKZ2j1pZhrVt6LMttgnOhFMs2XcvnVRiuIMQkmRBoMqq+LTM7oQ8s5zh7B60tVbZil1m6WXvlTegFd7m1RdWG5w+Z7XNeco9fYGWBQz+bCoF0DSWJUQeSSFmV6TjOWNqwtRVyG9Uhxi+5yOVmL3WSvY1-5SdmXpdw4xYjRrDVTtPXFgtz12l-qdSVt15WhlMZGW-BQMxJhkToAAL0xtxiw1gLBkg2+glY-Q1TzDuD4YQflruDalAIG7-aDn5rPNsuTVNZsCFxAEgQQlfv8FgQDtZAPU0A8k0F31ohpgQFYKsdAYJ0AABJBC0AWBYJH6hGBuIWEQVA38xZ0FELuUwHZjAgIBLiAADEJEHTMphqmp7TgkYBYwNiAA)
