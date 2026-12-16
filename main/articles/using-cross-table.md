# Using cross table

## `teal` application to use cross table with various datasets types

This vignette will guide you through the four parts to create a `teal`
application using various types of datasets using the cross table module
[`tm_t_crosstable()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_t_crosstable.md):

1.  Load libraries
2.  Create data sets
3.  Create an `app` variable
4.  Run the app

### 1 - Load libraries

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`teal.modules.general`](https://insightsengineering.github.io/teal.modules.general/)`)`` ``# used to create the app`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`` ``# used to modify data sets`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`rtables`](https://github.com/pharmaverse/rtables)`)`

### 2 - Create data sets

Inside this app 2 datasets will be used

1.  `ADSL` A wide data set with subject data
2.  `ADLB` A long data set with lab measurements for each subject

\
`data`` ``<-`` `[`within`](https://rdrr.io/r/base/with.html)`(``data``, ``{`\
`  ``ADSL`` ``<-`` ``teal.data``::`[`rADSL`](https://rdrr.io/pkg/teal.data/man/random_cdisc_data.html)\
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
[`tm_t_crosstable()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_t_crosstable.md)
using different combinations of data sets.

\
`# configuration for the single wide dataset`\
`mod1`` ``<-`` `[`tm_t_crosstable`](https://insightsengineering.github.io/teal.modules.general/reference/tm_t_crosstable.md)`(`\
`  label ``=`` ``"Single wide dataset"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` `[`names`](https://rdrr.io/r/base/names.html)`(``data``[[``"ADSL"``]``]``)``[``5``]``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE``,`\
`      ordered ``=`` ``TRUE`\
`    ``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` `[`names`](https://rdrr.io/r/base/names.html)`(``data``[[``"ADSL"``]``]``)``[``6``]``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the same long datasets (different subsets)`\
`mod2`` ``<-`` `[`tm_t_crosstable`](https://insightsengineering.github.io/teal.modules.general/reference/tm_t_crosstable.md)`(`\
`  label ``=`` ``"Same long datasets (different subsets)"``,`\
`  x ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``"AVISIT"``,`\
`      multiple ``=`` ``TRUE``,`\
`      fixed ``=`` ``FALSE``,`\
`      ordered ``=`` ``TRUE`\
`    ``)``,`\
`    ``teal.picks``::`[`values`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(``)`\
`  ``)``,`\
`  y ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADLB"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``tidyselect``::`[`everything`](https://tidyselect.r-lib.org/reference/everything.html)`(``)``,`\
`      selected ``=`` ``"LOQFL"``,`\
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
`    ``modules``(`\
`      label ``=`` ``"Cross table"``,`\
`      ``mod1``,`\
`      ``mod2`\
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
Shinylive](https://shinylive.io/r/app/#code=NobwRAdghgtgpmAXGKAHVA6ASmANGAYwHsIAXOMpMAGwEsAjAJykYE8AKcqajGIgEwCu1OAGcMAcwpxm1AJQACAMQLBouPwWkiCgozhRyWgBZwFaVAB0IdJiw79U1Vo0Uq1GrTr79aAM1YFfkMoBXVSUWtbZjZ2RlIoehFROWtghIUAHgBaLQNqAH10qHZUiGKs3IB3WlJjWgh2YtwFEGsFBQBBABEAZQAZSrzuDGLEREYegfau7v6AISGuHjGJnoWFAFIAPk2ZjphBBPJ2AGEACQBxU4UAXnNxPygCbUZ2Aih1AqrTRv2OhQXS5ZBQARgUAD8FJYwAA5GG4f4dIEKbZgyHQsAABQRSIUABUsABVACiGJh2Rh-zkNOsAF8ygArIgNAoAazgrFETRCihyQTgT2EpAKBF8ogIBWZrI5XOA0Hg3OKcgAutYVMQIH5aBJBMxSLQSAo-ERGCYzKIGhIRAoavwzMVwtYfOD+aQYAURXoiKJRAkknB2DNqIk4NQ7pjelabXaHSEnXgZgAPCPLDCoWgENmicYZrPc-5pvPZ8aOuARIMQAEAgjGFkEMQRmFTfpUqsAuSI9sdIuZkuIABuLFoiWSlerHVr9cb9wN-C5YbgL3GcAHMlYdStpS7E7Ci5ennuCrEPISwGAzb6rbAKpVcmAAFYVTuJ4dqAanGZ7oTSS-q9qk0PBQADFOn6XoST-AFTXtfRNG-YkSWpGZOxmQJZ3ydM+xzRBiwLbthh4PDS3jct8N3KdMxnTEWzbatUII3t83GIdGBHANyInSiG1EVNaHndQRGXRBV3XTcIAkbc8UEpdyHghRjyVEJz0vaYbzvYAADZnzxN8Pxte5QPAyC8QAoCjIg5D2zKMp1V0EhtV1fVDSrE0zTqC1YDMagSAkIJSIiBQmn8PwZAoUgwkEehwhSZ0BAAJiWD0vUYH0-VHQNg1DcN7hhXovIUHyJP8hIYqC3w-FC-QyEi6KyNSRN2xTDCRmI3DsPHAEmP7MsKzxbjqMvBY6I7KDupw1j2LHfq6yo3jZ34hchNIFc1zYcTJIY3cZIPeTmwANQASV6Q78VxAiDmFWhPwjH8TIu41aEA+SLPu3cYLC+S7upMbMLaodqEEE8yg6LaFHQwisOY9r806ns-uwkjSrIuGa1mnimzAdZ5hG0HftaxHB2HDLOOrAb5q0RadpWkS1o3eoJKkh7qaAmF+gAeQARWA68oMu99roMkCwIgvnHueiNXp+wsEehgGge5EGFBs6w7IaWoRzoAAvMwPPMdBrAsIZ1dITqKnuZoZh8YRqOt6aCLtk88RDegw0x05Ut9LQMvO3cXTFnx4qs0HrDKUQGdYTp0HYCwABJBFoFo4-URg1paIhUANEgKboP12FMHVjAi+5QQABnigAWFo7TqCMy8rmkwDpFUgA)
