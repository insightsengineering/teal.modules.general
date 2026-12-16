# Using regression plots

## `teal` application to use regression plot with various datasets types

This vignette will guide you through the four parts to create a `teal`
application using various types of datasets using the regression plot
module
[`tm_a_regression()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_a_regression.md):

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
[`tm_a_regression()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_a_regression.md)
using different combinations of data sets.

\
`# configuration for the single wide dataset`\
`mod1`` ``<-`` `[`tm_a_regression`](https://insightsengineering.github.io/teal.modules.general/reference/tm_a_regression.md)`(`\
`  label ``=`` ``"Single wide dataset"``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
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
`  regressor ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"SEX"``, ``"RACE"``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the two wide datasets`\
`mod2`` ``<-`` `[`tm_a_regression`](https://insightsengineering.github.io/teal.modules.general/reference/tm_a_regression.md)`(`\
`  label ``=`` ``"Two wide datasets"``,`\
`  default_plot_type ``=`` ``2``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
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
`  regressor ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"SEX"``, ``"RACE"``)``,`\
`      selected ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"RACE"``)``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the same long datasets (same subset)`\
`mod3`` ``<-`` `[`tm_a_regression`](https://insightsengineering.github.io/teal.modules.general/reference/tm_a_regression.md)`(`\
`  label ``=`` ``"Same long datasets (same subset)"``,`\
`  default_plot_type ``=`` ``2``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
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
`  regressor ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADTTE"``,`\
`      selected ``=`` ``"ADTTE"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"CNSR"``, ``"SEX"``)``,`\
`      selected ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"CNSR"``, ``"SEX"``)``,`\
`      multiple ``=`` ``TRUE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)`\
`)`\
\
`# configuration for the wide and long datasets`\
`mod4`` ``<-`` `[`tm_a_regression`](https://insightsengineering.github.io/teal.modules.general/reference/tm_a_regression.md)`(`\
`  label ``=`` ``"Wide and long datasets"``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"AVAL"``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``TRUE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  regressor ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"BMRKR1"``, ``"BMRKR2"``, ``"AGE"``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the same long datasets (different subsets)`\
`mod5`` ``<-`` `[`tm_a_regression`](https://insightsengineering.github.io/teal.modules.general/reference/tm_a_regression.md)`(`\
`  label ``=`` ``"Same long datasets (different subsets)"``,`\
`  default_plot_type ``=`` ``2``,`\
`  response ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"AVAL"``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``TRUE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  regressor ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"``,`\
`      selected ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"AGE"``, ``"BMRKR1"``, ``"BMRKR2"``, ``"SEX"``, ``"ARM"``)``,`\
`      selected ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"BMRKR1"``)``,`\
`      multiple ``=`` ``TRUE`\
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
`      label ``=`` ``"Regression plots"``,`\
`      ``mod1``,`\
`      ``mod2``,`\
`      ``mod3``,`\
`      ``mod4``,`\
`      ``mod5`\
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
Shinylive](https://shinylive.io/r/app/#code=NobwRAdghgtgpmAXGKAHVA6ASmANGAYwHsIAXOMpMAGwEsAjAJykYE8AKcqajGIgEwCu1OAGcMAcwpxm1AJQACAMQLBouPwWkiCgozhRyWgBZwFaVAB0IdJiw79U1Vo0Uq1GrTr79aAM1YFfkMoBXVSUWtg0lCAHgBaLQNqAH1oqHY5KJCFBIUAd1pSY1oIdnTcBRBrBQUAQQARAGUAGVzErh50xERGRtaFAFIAPkGa2oUYQRjydgAVLDmGgFUsBQBeBUYiQQh+dihxCEF4RloCecWAUQa5gFkFRIW5ptu7uUqARjksiFrGrBNdpJbgYbq9AFNcaNOZzK7AzpgkI9Pq3OHQhotABCCOSSJiKMa2KGo3GtSmMzg7AAwgAJADi1I25nEfigBG0jHYBEOcBS+VMZTJEzp9NyCk+CgAfgpLGAAHJy3DC2qihTDCXS2VgAAKSpVCgWy3hMrl8Tlwp+vwAvr8AFZEUopADWcFYonKIUUeX4cDZwlIKQIvlEBBSDqdrvdwGg8A96TkAF1rCpiBA-LQJIJmKRaCQFH4iIwTGZRKUJCICrRfUEQuFrD5JXlSDAUlAUvoJPpRGWSOxxtQoPQ4NRmXKmuXK4Ua+l63hxt3UCR1MzEahzs7RD11wRN-2-hM1xut4hZ3AIvuJhMCMZHQQxGOwP0WvqD1f1CIOZ5NnLnxa3woHzCkeu4ngAbiwtBDiIHoGjed4PpsFxylidxYAA0lgnxKtqqEYVgABMcpAQBtQfnAX6aD+YB4Zh2HzqRkwBrQThmJsABidQtE0VzKoxGYAB7fgonHcVclrjCRtSdt2ohFqueI7pu27Hpeh6KcePRnhecG3uciHan+DFXmRI4UeQVGGc0L5gJafFXiBymIBBZzQWIalXvB+miMyyFPvS4l4NqPEABo4XKWB1NSgVSSZ5GUY+dQBa+JlMdQuascyRq8QagnCaJPESQevy-CmugkBmWY5nmfyFsWxRmKQ+Q6NOZjaZEEA+ARCKtu2MliL2QoHoOw6jtRczNVWM51uekTGUEfpQAGKROEQgakKwqBsQoBH2VsYhLhAK6bI5J5KbBAGnVpM06YxXn3j51FGXt75mQlT3Wf+V6xbUV3OZBbkXal90GX5tFYeFNFoZhRFgD9EzxRZj7g-RL0TFM6UsZWHFcTxaO1HllkFeJAG-LUsX9T28knRpoEqaBHkgjw53XTE4RAyZIOPVZrQpXFb1Ix9vO2aTaN-S5UH0DBjO1Fzvn9v5gWVOOVxhUFEVRTF+NhALwl+UlSvapF0XEdrGMZdjhpYMa2uE8yxNFeT1ilRAqYVZm2aGDVBbyQ1YSwGY1AkBItZs7NCjsKIAdhII9DhL8PgAMw9W2HZwF2A01WpI0jo+TTR0HEAh+1EdR-AMdx+eWTzb6-rpStQfrZt227QuB3Lttf3nYzf3tTLuh6Q9iVokrBqI8Jv4j19Ezw+LANS+5ukIdz+sAGpcZD1Lyk0WCm2PuuWb+682WbzGZTjYm27QQlE7jJPfWLtNORB1CCO5ZOAXtlNycWNOgiziBu7ASfiePuS9vLD1hKPRi49D5PiniLB+wD-6aX+q5BeHNPKD1BgrA2m9t673VmAUKe8YEH3lr+ZKRCt470hiQuGp9MbnytsaOyyDmaoJfm-D0H8SrWDKmmSqntcz5jqiWKaZgoB7AUIXYuN0Oo+AACwpz6unWSWcBxDlztRAA6tWSR0jZGh15BEPmi4O4KRQXTQBql2EYAAWAu62DuaT2xHzV6n5BZWTcYgmej8rHP3ntLcBQ8nrH3cQjchYSN7zSvObLG21iZXxvlla298-F2IAVw9+kkv5qIGtTJm9jUFAMuiA1mJjMHXmccPYW2tYG1JsmwspATwJBMXk45eFCob4VRrhaGhFIZ4IYfvTxE9FYRPJGfS22Vkn5Tvo7QCzt+Gu3KumD21VRG+1MP7cuRiS7lH8H4GQFBSAV3ZgnAQABWFRacM49g0cNLRY1goF2DsY9mEdfB+GOfoMg5zZrVz2rXJa9dVpNy2syVuB5zFHU7uUmxDNMmoMccDGpH0fH1Kid4rE09yb+I4dYiWgN+5y2iSfUZ5lxl1HCbE9G0zEl3zmZZbKzSHIIuyTw3Jbd7k-0sYSpypT2WtIqezUl6KcWTJ1mMuBRJcW+Pxciol7SqmywlWvGJysJlEJRpDcGsMtX0K1XULAdxSGpQaUhXBVCtW6pGYxeJzDWWiyVYE1+OTirLIgGVUoRQoJ0AAF6NR2RYawFhgS+tIGpdIzIKjjB8MIAyCbgkAWTR01KOcXkRXyQ8-M4K5pmwEJ8Qt-BoWpSTiWxRJarmLL4UdEoEBWB1HQAcdAAASQQtBKgWDbeoRgYEZCVCIKgERR1mR0FEFG0wmZjBnM2J8AADARKtU1ijMkXcun4YBrSJiAA)
