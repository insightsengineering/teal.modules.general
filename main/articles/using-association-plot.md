# Using association plot

## `teal` application to use association plot with various datasets types

This vignette will guide you through the four parts to create a `teal`
application using various types of datasets using the association plot
module
[`tm_g_association()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_association.md):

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
[`tm_g_association()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_association.md)
using different combinations of data sets.

\
`# configuration for a single wide dataset`\
`mod1`` ``<-`` `[`tm_g_association`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_association.md)`(`\
`  label ``=`` ``"Single wide dataset"``,`\
`  ref ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``"BMRKR1"``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  vars ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for two wide datasets`\
`mod2`` ``<-`` `[`tm_g_association`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_association.md)`(`\
`  label ``=`` ``"Two wide datasets"``,`\
`  ref ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"SEX"``, ``"STRATA1"``, ``"RACE"``)``,`\
`      selected ``=`` ``"STRATA1"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  vars ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"SEX"``, ``"RACE"``, ``"COUNTRY"``)``,`\
`      selected ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"COUNTRY"``, ``"RACE"``)``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for multiple long datasets`\
`mod3`` ``<-`` `[`tm_g_association`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_association.md)`(`\
`  label ``=`` ``"Multiple different long datasets"``,`\
`  ref ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADTTE"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  vars ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVALC"``, ``"BMRKR1"``, ``"BMRKR2"``, ``"ARM"``)``,`\
`      selected ``=`` ``"AVALC"``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for wide and long datasets`\
`mod4`` ``<-`` `[`tm_g_association`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_association.md)`(`\
`  label ``=`` ``"Wide and long datasets"``,`\
`  ref ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"PARAMCD"``, ``"PARAM"``, ``"AVISIT"``)``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  vars ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"SEX"``, ``"AGE"``, ``"RACE"``, ``"COUNTRY"``, ``"BMRKR1"``, ``"STRATA1"``, ``"ARM"``)``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the same long dataset (same subsets)`\
`mod5`` ``<-`` `[`tm_g_association`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_association.md)`(`\
`  label ``=`` ``"Same long datasets (same subsets)"``,`\
`  ref ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"AVALC"``)``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  vars ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``"RACE"``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the same long dataset (different subsets)`\
`mod6`` ``<-`` `[`tm_g_association`](https://insightsengineering.github.io/teal.modules.general/reference/tm_g_association.md)`(`\
`  label ``=`` ``"Same long datasets (different subsets)"``,`\
`  ref ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"CHG2"``, ``"PCHG2"``)``,`\
`      selected ``=`` ``"AVAL"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  vars ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``"STRATA1"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)`\
`)`\
\
`# initialize the app`\
`app`` ``<-`` ``init``(`\
`  data ``=`` ``data``,`\
`  modules ``=`` ``modules``(`\
`    ``# tm_g_association ----`\
`    ``modules``(`\
`      label ``=`` ``"Association plot"``,`\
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
Shinylive](https://shinylive.io/r/app/#code=NobwRAdghgtgpmAXGKAHVA6ASmANGAYwHsIAXOMpMAGwEsAjAJykYE8AKcqajGIgEwCu1OAGcMAcwpxm1AJQACAMQLBouPwWkiCgozhRyWgBZwFaVAB0IdJiw79U1Vo0Uq1GrTr79aAM1YFfkMoBXVSUWtg0lCAHgBaLQNqAH1oqHY5KJCFBIUAd1pSY1oIdnTcBRBrBQUAQQARAGUAGVzErh50xERGRtaFAFIAPkGa2oUYQRjydgAVLDmGgFUsBQBeBUYiQQh+dihxCEF4RloCecWAUQa5gFkFRIW5ptu7uUqARjksiFrGrBNdpJbgYbq9AFNcaNOZzK7AzpgkI9Pq3OHQhotABCCOSSJiKMa2KGo3GtSmMzg7AAwgAJADi1I25nEfigBG0jHYBEOcBS+VMZTJEzp9NyCk+CgAfgpLGAAHJy3DC2qihTDCXS2VgAAKSpVCgWy3hMrl8Tlwp+vwAvr8AFZEUopADWcFYonKIUUeX4cDZwlIKQIvlEBBSDqdrvdwGg8A96TkAF1rCpiBA-LQJIJmKRaCQFH4iIxzGFShIRAVaL6giFwtYfJK8qQYCkJClDqIiARaIY80K-gpqFB6HBqMy5U0yxXCtX0nW8ON9H5mYjUOdnaIemuCBv2MLV+vN4g53AInuBxNdMZHQQxOOwP0WvqLxN1CIOZ5NnLHxaXx993i24bj0ABuLA9vQIgegaBDXucd6bLm-DuqOcAcj0cAgTIrDFGWmTKi+tRvmh5CaF+YBYncWAANJYJ8z6XrUGYAB6fgoABidQtE0VyWuM-4DmBjCiCugGHluh7npeB47keJ5njBcG3iJ5E-guhFhKhH5kdqamWgR0libJoHgcOUFSYxsE3ghWhVih76kBhWFsLhEASPhBrEdp951PSvHqYxkwBrQThmJsRpXAZjEsWxnHcbxf78dYvwproJAZlmOZ9gWRZaPkOgzmY8mRBAPgAEwIi2bYdl2Pa5iQFlDiOY7kXM+WVrOtanpEAVbH6omgkBR5DRZtQycBx5dQpGlWfBKm6c0T69ZeXmkT5i2-peAmGYN4mIEJEHmYp1nzRc35+Uq2o8QAGpdE4LHUcx1PReDalgdTUv522MatbH3e9T0vVFl5TNQuahcycU8cDEwxTpUMJVt-FRUJ83jcNkkAbtxmTTE4TQTNSk2d+G3La+WlrappP6VjPBDSZZxmWIo0TLNynMmdD4Xa9E5XLdPNgO9n13WA1IAPLLPKCwAJpyt9K0U2xnO+f5lRyuLksyyLQtfTD5LBRD4VYMaesFrQrHw1xPF8QOvwpRAqbpZm2a9vmhbFqD4MVtQJASDWePdfWAgAMyVa27aiJ23au-2tRNaO953AbFa+H4fgyBQpCDr7-u8hEDF9cuiFGRNI20xg9O43nBOBWzxMPmi-k0y+6MM4dzPHXNzKYdhrnufLEyeyFFabAjptw5DVuIxMvy1N9qMDXTe1ly3JdyVNNeWUT80k4CBcKw5f0N3vYDNztS84wdTOb5edenXuD4AGpcdSIuUTRdFv1RtFlSLdRYHcOWptfo6W-M-For8yb6zBsPMKhpjaRQNBPUeU8bZz2StYVKaYMou3qn8d2HUzBQD2NnNyud8ZB34AAFjDtVSOtUY6NWHAnciAB1KsRCSE+zIcVAuS5F4V2XpjVe2MJrFRZrUO+60T7AMVqA4+UJT5-hhq3faplIId0JidDmD8dT-zqHcakDQRZ6PeoAgWdRH4AEkmhWLmEAg0Q9DYcSnuPc2sVUGJVtijFgaM14SVkizVR4jO7sypq0fe5ND7yL0so8ulcr4aJvqzbeOjeb8zVlzVWb0PrZPVhLKWWBZYC3frRIGV0HqAz-gAhxGknEj3gSbJB7jLbxTQQoO2mCHZpXTM7LKbtcrFDMKIWAZhuF+3kgodgIz4BhEEPQfGvwfAAFZaERyjnVPsTDmr3iaKM0hEyN5TJmcM+Ziy+H9WLqIjGgT4l7RCVoruVMT5nwmKoxJR1HlhN0A-SxXE-7gMgQPIicifLgMidAr2cCx7NItpPNpXi54+OEgIyuK9z6CJxg82uqTnmKNeWNfxajGZJIkVebRiE7KrScr3EobkPIaRAfeHWEKgowOcRFNxcKUEIqRrbDBEAsFO0yjHHKxYhlhH2eM8hp4pmp3TvoMgcyFndSWQIAAbGsmq0c8HbJYVdKVOdipyv8AqzOyrzm9X4Vci+pdhEYsrtireFKFrYk2jPFRRKPmaJxS65W4KBail-gLHUQbamBSZapANpt6nQtcbCjxvKZ7I3GAvG1mK7W3JEba9eAdpq+qea6rE7qkV3Mvuoz5BbvlIXsiRGlLk6X91kdE3ZlTnqstjfC6GCbWnWzidmjNR4wLUEEMzWeHSBWpVKEUHsdAABeZgJUWGsBYYE07SAWXSMyCo4wfDCBsnuytEwVDNnDtqzZ+Z4hXvNC+Q9PrGLxxarpehOrspOCIKQDtAhPgxoEGVX9-Bg4AaoQB5ZAH1XtM6RAUQdLWB1HQAcdAAASQQtBKgWCQ+oRgzlKhEFQHg+adBRAbtMJmYwWdNifAAAxlRAx1YozJqO0Z+GAa0iYgA)
