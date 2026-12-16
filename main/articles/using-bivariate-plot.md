# Using bivariate plot

## `teal` application to use bivariate plot with various datasets types

This vignette will guide you through the four parts to create a `teal`
application using various types of datasets using the bivariate plot
module
[`tm_g_bivariate()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_bivariate.md):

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
[`tm_g_bivariate()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_bivariate.md)
using different combinations of data sets.

\
`# configuration for the single wide dataset`\
`mod1`` ``<-`` `[`tm_g_bivariate`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_bivariate.md)`(`\
`  label ``=`` ``"Single wide dataset"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``"BMRKR1"``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``"SEX"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  row_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  col_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``NULL``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the two wide datasets`\
`mod2`` ``<-`` `[`tm_g_bivariate`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_bivariate.md)`(`\
`  label ``=`` ``"Two wide datasets"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR1"``, ``"AGE"``, ``"SEX"``, ``"STRATA1"``, ``"RACE"``)``,`\
`      selected ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR1"``)``,`\
`      multiple ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"COUNTRY"``, ``"AGE"``, ``"RACE"``)``,`\
`      selected ``=`` ``"RACE"``,`\
`      multiple ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  row_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  col_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the multiple different long datasets`\
`mod3`` ``<-`` `[`tm_g_bivariate`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_bivariate.md)`(`\
`  label ``=`` ``"Multiple different long datasets"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVALC"``, ``"AVAL"``)``,`\
`      selected ``=`` ``"AVALC"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADTTE"``,`\
`      selected ``=`` ``"ADTTE"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"CNSR"``)``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  row_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"COUNTRY"``, ``"ARM"``, ``"PARAMCD"``, ``"AVISIT"``)``,`\
`      selected ``=`` ``"SEX"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  col_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  color_settings ``=`` ``TRUE``,`\
`  color ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``"SEX"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  fill ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``"SEX"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  size ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"BMRKR1"``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  plot_height ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``600``, ``200``, ``2000``)``,`\
`  ggtheme ``=`` ``"gray"`\
`)`\
\
`# configuration for the wide and long datasets`\
`mod4`` ``<-`` `[`tm_g_bivariate`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_bivariate.md)`(`\
`  label ``=`` ``"Wide and long datasets"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVALC"``, ``"AVAL"``)``,`\
`      selected ``=`` ``"AVALC"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR1"``, ``"SEX"``, ``"AGE"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``"BMRKR1"``,`\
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
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"ARMCD"``, ``"PARAMCD"``)``,`\
`      selected ``=`` ``"SEX"``,`\
`      multiple ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  col_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"ARMCD"``, ``"PARAMCD"``, ``"AVISIT"``)``,`\
`      selected ``=`` ``"ARMCD"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the wide and multiple long datasets`\
`mod5`` ``<-`` `[`tm_g_bivariate`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_bivariate.md)`(`\
`  label ``=`` ``"Wide and multiple long datasets"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVALC"``, ``"AVAL"``)``,`\
`      selected ``=`` ``"AVALC"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR1"``, ``"SEX"``, ``"AGE"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``"BMRKR1"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  row_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ARMCD"``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  col_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"AGE"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  color_settings ``=`` ``TRUE``,`\
`  color ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``"SEX"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  fill ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``"SEX"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  size ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"BMRKR1"``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  plot_height ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``600``, ``200``, ``2000``)``,`\
`  ggtheme ``=`` ``"gray"`\
`)`\
\
`# Configuration for the same long datasets (same subset)`\
`mod6`` ``<-`` `[`tm_g_bivariate`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_bivariate.md)`(`\
`  label ``=`` ``"Same long datasets (same subset)"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVALC"``, ``"AVAL"``)``,`\
`      selected ``=`` ``"AVALC"``,`\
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
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"COUNTRY"``, ``"ARMCD"``, ``"BMRKR1"``, ``"BMRKR2"``)``,`\
`      selected ``=`` ``"BMRKR1"``,`\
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
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVISIT"``, ``"PARAMCD"``)``,`\
`      selected ``=`` ``"PARAMCD"``,`\
`      multiple ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  col_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVISIT"``, ``"PARAMCD"``)``,`\
`      selected ``=`` ``"AVISIT"``,`\
`      multiple ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# Configuration for the same datasets (different subsets)`\
`mod7`` ``<-`` `[`tm_g_bivariate`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_bivariate.md)`(`\
`  label ``=`` ``"Same datasets (different subsets)"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"AVAL"``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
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
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  row_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"RACE"``, ``"SEX"``, ``"ARMCD"``, ``"ACTARMCD"``)``,`\
`      selected ``=`` ``NULL``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  col_facet ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"RACE"``, ``"SEX"``, ``"ARMCD"``, ``"ACTARMCD"``)``,`\
`      selected ``=`` ``"ARMCD"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  color_settings ``=`` ``TRUE``,`\
`  color ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``"SEX"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  fill ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` ``"SEX"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  size ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"BMRKR1"``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  plot_height ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``600``, ``200``, ``2000``)``,`\
`  ggtheme ``=`` ``"gray"`\
`)`\
\
`# initialize the app`\
`app`` ``<-`` ``init``(`\
`  data ``=`` ``data``,`\
`  modules ``=`` ``modules``(`\
`    ``# tm_g_bivariate ------`\
`    ``modules``(`\
`      label ``=`` ``"Bivariate plot"``,`\
`      ``mod1``,`\
`      ``mod2``,`\
`      ``mod3``,`\
`      ``mod4``,`\
`      ``mod5``,`\
`      ``mod6``,`\
`      ``mod7`\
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
Shinylive](https://shinylive.io/r/app/#code=NobwRAdghgtgpmAXGKAHVA6ASmANGAYwHsIAXOMpMAGwEsAjAJykYE8AKcqajGIgEwCu1OAGcMAcwpxm1AJQACAMQLBouPwWkiCgozhRyWgBZwFaVAB0IdJiw79U1Vo0Uq1GrTr79aAM1YFfkMoBXVSUWtg0lCAHgBaLQNqAH1oqHY5KJCFBIUAd1pSY1oIdnTcBRBrBQUAQQARAGUAGVzErh50xERGRtaFAFIAPkGa2oUYQRjydgAVLDmGgFUsBQBeBUYiQQh+dihxCEF4RloCecWAUQa5gFkFRIW5ptu7uUqARjksiFrGrBNdpJbgYbq9AFNcaNOZzK7AzpgkI9Pq3OHQhotABCCOSSJiKMa2KGo3GtSmMzg7AAwgAJADi1I25nEfigBG0jHYBEOcBS+VMZTJEzp9NyCk+CgAfgpLGAAHJy3DC2qihTDCXS2VgAAKSpVCgWy3hMrl8Tlwp+vwAvr8AFZEUopADWcFYonKIUUeX4cDZwlIKQIvlEBBSDqdrvdwGg8A96TkAF1rCpiBA-LQJIJmKRaCQFH4iIwTGZRKUJCICrRfUEQuFrD5JXlSDAUhIUvRaAA3Fi0QxU8bUKD0ODUZlyprlyuFGvpet4cYAD2ZiNQ52doh6a4IG-YwtX683iDncAie7+E1qBGMjoIYnHYH6LQtF9qH33eO3G56PbOw5EHoGtet73psub8O6o5wByPRwF2MisMU5aZMqr4TOoIgcp4mxylidxYAA0lgnz6mhtQZou2EKAAYnULRNFclrjO+F6BGBn6Hluh7npeB47keJ5nkBN7nKB2pPi+l4sbxHH8T+vb-mIPGXroIl3qIK7VpBmGkLB8FsEhEASChBoYdB5CaDhYAMQAGqRKmTAGtBOGYmy0fRVyoQ5FFUe5DFMRe0lbEQ+QpGyd6kCusnfogX6AWhfExYJ8UOcBokaVZElgJaXkTIlR6-n29AAcpl5pepmkQWZMGIHBCGGcZQWXtVFnMvKywtC0uWXlM1C5i5zJ+Z5Bo+ZZNF0f5aG-G+uXEKk4WnlFoJxVx-GlSCPArcedanilKnlWJcpZTlH7LZxiCFYpe1lWpYngdp5l6fVJRGSZZFhFBWFje1nXdRMo2DRNjFTcx1i-CmugkBmWY5nmfyFsWxRmKQ+Q6DOZjJQ2AgAEwIq27adpdsyDsOo4PnMqNVrOO0RPZCjLuxZ1ybF3GnZt53JetV63Rl4nNM+C7vS1VFHfzkkTE1G0YFtl3FUpwkgbzFy4fhREkXg4n0oxGsTlcdk69ZCx1HMdTq5UcpYHU1La5LtTC2NytgHhhHEXKtuOX1zmVm5QMBTN4xsVLW1xet+U9JzCvpQ+WV-Xbn2tZlYvZVNf1hxdCly9dEwHUre5gNSADyyzygsACaSqa9r5tgJb1tu7HH06SLNdW1XBq9f13vjR5fsKEF2yhQtkWM+zzMh2z0sczTWfc4r0dJydCXRQVGclZHFVgVpLVPQZL2NQ39ttR1XXt05A0+x5DcAxfk1Scxs1EPN7KLSPk9j6zS9M0l09c6pc+J60cW-tP6jxirLNe70c6VQejVOqu9kLu0PpsH6J93ody9q5buDEr60EomNIavdfjgwgKmKGmZsyGDhgWIsJYPadwxv4PwMgKCRWoCQCQtYYjhEiBAHwABmPGbYOzdgUsTC8Q4RxjisncM+lZfB+CYfoMgCg2FGU4byWmgtagMyDudceIC37fy4btX+UDE6Ajps1eOzdIRAL7qnZe8k-yZ1MTzZkjs6gADU6LUgrkdbxAtEHWLGv4nxliJjoPPlg4a71r7RMXjJL+K9qCCCUtNexAclqgKPPoxJ2Tw4-3XodR8aI25C2CfPWE2sEl5UcenZxEDUpuM2B4gJfj87yiaFgeupkKmZTaVolSkSu5DRwXgwGPcU4TxltwVJHp0n9xCmFZ+w9dHvzWtMqexihKQOaXzCxgyrFNxCSUg5NTahp3AfLXZ-9dB51su02uVdtSF2LmXdpdQsB3HaTqT5dQ7jUgaB8zxABJJoIK5g9PKcch8DzDkRNkZg0ZI1cG+V9lMgxMyUlpPvuMOayyIpZMMTkj+eTiUFO2TPP+UcAECwPn0vmgDk5SQcUkpxRVGn7T2Y7OF1cnlQockghQKCG7DKRUDMZaLJl30Cg-NhjAUjhFzEZXmRoYlXkfjQ1+wdSW1LZdtSlrjbmiyZfSmFtK7GS0uava5TTbk8r1o81u7TXklywOXMAQTzXal5afT2UTkWxNRfg9FMrgHkVoNQKRayYq5L1fkg1GiqVmMZXS3p3qTUC3OTGleDTbVcvtfcx1Bt+UG1de8z1ZrzLN19WgxFEzsEovGTfYGYaMkXjLAAL0wWnONFy6kRxuTS1N4S44ZpKUy7N1q83Ju5XnOoWt2nOzVgKlSQqjqLvheSetLbJUhulRLXFF4nBEEDKYTMxhVkXAAGwAAZb2VGxvex997b1BQkBIJG8AHwSGYKwF8xDSHpnIbDfMCNaHo3MHsFR7D1HcKxvwAALIIgmIi-xiNqBIsmVkADq1YzBQGg6ojhmNBk6N7bq-t+rB12uHaLA5VavrzzORislMyZ1GuHa0sJBsvF0VXUc6tJy+MtF8VuuhGCG3qpUnEghrH43kvTti+ZR7aiBwoxszFWyk2cY3iO8T66J1Zvk1RhNVzZ2FpVi7M2Pri3VwXc8i2zqy1FzdR6r1QmHzLtduJsVUm91ScIblAeBKX45tWruTZzMaMFro6cqEBmGX0YS1Oup5ndNiQdfrPlzn7NfMBT8v5AKgWVvTZ5qytaHJ+ZbUFvFj9QurI05FrT0XClDr08l0djdyv7JSyZ8L9SOX5pupZ6ydntSlry8Vwrltpu8dBeCyFpXoU9aOvlkroqd3RICzVkGgUwbWAhmmaGFDcxgZoUjKmBHoN+eI3B3aCGACsKHhFEwHOI0m0a5R4ZrIRzQt3YOkdyuRupfaBsxZG3F2xiXx3Q9S-q9LRTc6hNE8C-jy3BVJcfAEsTm3-UjIlU2qVt8JasrM7MnFsrMnar0ZR8HbXaMdaM11wzx1+vTqGxZrjedvM2d1tlyuTq64ubee6gT6Ese8669V7bRP90k7fKp4Kg8VlEp1Zptj2nuEZd5qLbELOsdEixJasninEfteKZ8ubjGE7CuPnj+h-m5eBfZ2linKmqcXnxUPNXtONcKa2hD7OezM0G9hwvV3CObVc701lj5m6cvC+ruWsXGO10MpFX6x3u7ne7bbUFOaRZFWnmVRIVVWBjRyq1QNsHacg+zyh0nG3NiI8sqi2A6POv3FFoF05pPLzXMVo80xirdms+SZz0G5t8S9vhoLJG6NTWs514Z7FpnMcysj-0-D8nHGkfd-50Lxz+dB+p+H7bw-vmtuBu8sGl3+fcpdp7aDunK-DX74tTD1bzPmWk-b7mznLvFpedBPbUKXNPQTLfDdMpKra-QnKfYnVtQ9T3WoE9M9OAC9K9dgO9B9BQJ9XA-At9XKD9L9TBOUX9KAf9ZOQDBQakMhGGShc7RGUwMIWAMwO7ZKBQdgUQNgsIQQegcIX4Hwa9F7QmURd7TDT7WFXgjg6eLgng79UQfgwQumEHfVWvAdVfSHdfBoBjTfC-eLE3f-dlK6IAu5FHXHcSAZc-GxHHaXOAy+XPGfB-anGvV-TQ9-C3XXQwr-KAnwnfM3TvD-cwsbXvFufvOUFPD1KbArA2cA6ubzbGcXMdb-eI8fANeA2-afOTFwi8ELH3GndZZrTXVrTwxnS3XQhLZvYTSoowlrDvPfLwg-bHMFCFGbf5WImwk5X5WbWIh3CfZw5Aufb3VXQo2Ndw6jLQ4PY1Hw6o5jPrNveogA0w4I1pVopbauHojokrLo6OBbNoq-fHcVA9RXfbCAGgug4DBgs7eGC7FghQjGOQ8oRhZhZRJQgQ3aIQgQAAdlELQz7AwxUSkIq14M4OeIUVeMineO4SyDI19yKOXw8J02CL12N18IMKNzqJKIaMAJROx3RzmP6QJPSIJ0cIQPlyQLn1M0COU0yCV3Uxf392pMDymIbx0P13RJbw5ICPY1xKaKJLTRWz8JE3sKOKd3JPvz-yWPklpIWWCyWQKLcKZPpzKLXwqI5MJL5m5Mj13z5PKOR3COP15XEnWw+WpBNlNIgIl29UzzrTFMnyyMQNqy93q0VKX1DiRO1zxMxM5JqO1MWOxOWJcVWLzkm1szCKtz6PEnNMjJ2M1LW2txJOOMbQlLzyGPbQ1XlWL1IFL3L0rzq3lXhPGOVLf2RP5P03jJ-x5POnN31OaONL72PyiOSO6z8MqyGQcJTMdIpOdIjSjSLJJRLM9JMW9Kb30Jb0nR1MCMaLrOAMv0TybNP3c0rPbJ6k7Ok0vFk1DXTKCifwHIi0RMmNVO0IqNNXHJqMnIDIDxrKCPLI8VAKsxXStJSOFITyTPFO7MlNOLnzQJSHPQkEvW7xwJfQINfXfU-VMG-SsgoKoIOwgAhlKCKD7DoG7VoQsGsAsGBEQtIGUnSGZAqHGB8GEDEiIs5VqBUBbCETEPQzMHiDovouFFIuGwmCwy+ydn+P7AUDQOlwEE+FFRxn4v4D4UEsQ0Ese0EuvUEu+MITgtEBelYDqHQAOHQAABJBBaBKgLAVL1BGB9JKgiBUAbjeY6BRAcL-zALNhPhb1sZRKqZihmQrKbKfgwBrREwgA)
