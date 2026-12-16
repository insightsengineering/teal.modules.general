# Using outliers module

## `teal` application to analyze and report outliers with various datasets types.

This vignette will guide you through the four parts to create a `teal`
application using various types of datasets using the outliers module
[`tm_outliers()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_outliers.md):

1.  Load libraries
2.  Create data sets
3.  Create an `app` variable
4.  Run the app

### 1 - Load libraries

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`teal.modules.general`](https://insightsengineering.github.io/teal.modules.general/)`)`` ``# used to create the app`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`` ``# used to modify data sets`

### 2 - Create data sets

Inside this app 3 datasets will be used

1.  `ADSL` A wide data set with subject data
2.  `ADRS` A long data set with response data for subjects at different
    time points of the study
3.  `ADLB` A long data set with lab measurements for each subject

\
`data`` ``<-`` ``teal_data``(``)`\
`data`` ``<-`` `[`within`](https://rdrr.io/r/base/with.html)`(``data``, ``{`\
`  ``ADSL`` ``<-`` ``teal.data``::`[`rADSL`](https://rdrr.io/pkg/teal.data/man/random_cdisc_data.html)\
`  ``ADRS`` ``<-`` ``teal.data``::`[`rADRS`](https://rdrr.io/pkg/teal.data/man/random_cdisc_data.html)\
`  ``ADLB`` ``<-`` ``teal.data``::`[`rADLB`](https://rdrr.io/pkg/teal.data/man/random_cdisc_data.html)\
`}``)`\
`join_keys``(``data``)`` ``<-`` ``default_cdisc_join_keys``[`[`names`](https://rdrr.io/r/base/names.html)`(``data``)``]`

### 3 - Create an `app` variable

This is the most important section. We will use the
[`teal::init()`](https://rdrr.io/pkg/teal/man/init.html) function to
create an app. The data will be handed over using
[`teal.data::teal_data()`](https://rdrr.io/pkg/teal.data/man/teal_data.html).
The app itself will be constructed by multiple calls of
[`tm_outliers()`](https://insightsengineering.github.io/teal.modules.general/reference/tm_outliers.md)
using different combinations of data sets.

\
`# configuration for the single wide dataset`\
`mod1`` ``<-`` `[`tm_outliers`](https://insightsengineering.github.io/teal.modules.general/reference/tm_outliers.md)`(`\
`  label ``=`` ``"Single wide dataset"``,`\
`  outlier_var ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"BMRKR1"``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  categorical_var ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``"ADSL"``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``teal.picks``::`[`is_categorical`](https://rdrr.io/pkg/teal.picks/man/tidyselectors.html)`(``)``,`\
`      selected ``=`` ``"RACE"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)`\
`)`\
\
`# configuration for the wide and long datasets`\
`mod2`` ``<-`` `[`tm_outliers`](https://insightsengineering.github.io/teal.modules.general/reference/tm_outliers.md)`(`\
`  label ``=`` ``"Wide and long datasets"``,`\
`  outlier_var ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"ADSL"``, ``"ADLB"``)``,`\
`      selected ``=`` ``"ADSL"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"AGE"``, ``"BMRKR1"``)``, `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"CHG2"``)``)``,`\
`      selected ``=`` ``"AGE"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  categorical_var ``=`\
`    ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`        choices ``=`` ``"ADSL"`\
`      ``)``,`\
`      ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`        choices ``=`` ``teal.picks``::`[`is_categorical`](https://rdrr.io/pkg/teal.picks/man/tidyselectors.html)`(``)``,`\
`        selected ``=`` ``"RACE"``,`\
`        multiple ``=`` ``FALSE``,`\
`        fixed ``=`` ``FALSE`\
`      ``)`\
`    ``)`\
`)`\
\
`# configuration for the multiple long datasets`\
`mod3`` ``<-`` `[`tm_outliers`](https://insightsengineering.github.io/teal.modules.general/reference/tm_outliers.md)`(`\
`  label ``=`` ``"Multiple long datasets"``,`\
`  outlier_var ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"ADRS"``, ``"ADLB"``)``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"ADY"``, ``"EOSDY"``)``, `[`c`](https://rdrr.io/r/base/c.html)`(``"AVAL"``, ``"CHG2"``)``)``,`\
`      selected ``=`` ``"ADY"``,`\
`      multiple ``=`` ``FALSE``,`\
`      fixed ``=`` ``FALSE`\
`    ``)`\
`  ``)``,`\
`  categorical_var ``=`` ``teal.picks``::`[`picks`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`    ``teal.picks``::`[`datasets`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"ADRS"``, ``"ADLB"``)``,`\
`      selected ``=`` ``"ADRS"`\
`    ``)``,`\
`    ``teal.picks``::`[`variables`](https://rdrr.io/pkg/teal.picks/man/picks.html)`(`\
`      choices ``=`` ``teal.picks``::`[`is_categorical`](https://rdrr.io/pkg/teal.picks/man/tidyselectors.html)`(``)``,`\
`      selected ``=`` ``"ARM"``,`\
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
`    ``# tm_outliers ----`\
`    ``modules``(`\
`      label ``=`` ``"Outliers module"``,`\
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
Shinylive](https://shinylive.io/r/app/#code=NobwRAdghgtgpmAXGKAHVA6ASmANGAYwHsIAXOMpMAGwEsAjAJykYE8AKcqajGIgEwCu1OAGcMAcwpxm1AJQACAMQLBouPwWkiCgozhRyWgBZwFaVAB0IdJiw79U1Vo0Uq1GrTr79aAM1YFfkMoBXVSUWtg0lCAHgBaLQNqAH1oqHY5KJCFBIUAd1pSY1oIdnTcBRBrBQUAQQARAGUAGVzErh50xERGRtaa+oasJvak7gxu3saRwcaWgCExzsmQnr6GxesAXyyIACsiUpSAazhWUXKQxTz+OD8oYVIUgl9RAhTD47OL4Gh4S7pOQAXWsKmIED8tAkgmYpFoJAUfiIjBMZlEpQkIgKtDuQRC4WsPgAjMsYCkiIJSHQZJdBtQoPQ4NQFABeBSWMBNTHYwp49KEvCDSnU2gyFIANxYbPGPFQtAIJ1EPXlirpEFqtRWqqVPQFcAi7EGmt0xiOBDEMs5-RanNwxs16hEBHImnZ1uatrADrk9o1mu1Ct1iCljFojJE6pNtQIZoVlvZBCNYDqAHEAKJ2jlgBYAWSwAGksMTOb6HbUnXAXZ53SmM3by0jaAAPGsKABidRaTUz-tqe37fpjhjgEhRCu4kul7MDapVQajAeSGB1ysQ+sNjdj5oT2ZtDb7juZVddVpTns5PqHS4mq56ofD9EjRsPMbjFtEMtnwdooheI7HMMCG4TJrxNStqzdbMsDqABhTMhVfBQYCeWgnDMdlO27dMwM1KFWygrCex9QY9j2MFdBIKEYThBENWRVFijMPkzCgCBNGoEgJHxGJwkiCAfAAJjJCkqRpRhFwZJkWVrAB1XFWPYhROIgbiN0iRDahFcSp1RGdlzvRBVxfE1vzXdSTOjbd40-RNk33PA902BZS1witj0gs8HKvB0zPvFhH2fLd313JMk2tetHM5PNC2LVzdHsgA1Lss05WCAAlU0E0syyQiDT1rNMELc5DUPQmUiJwxt8LbSqSP9XLh3IQCJ1SUM2V8gyF3nNVLNMrq53XAkDUXaNTR3WynIGb0kMa6M-JDAKIzEPqrJCyaFt-f9mvHYDqFAxt3OdAroLg4rDtK6h4XKzCux7Erahqwi7t7MaB01MjrAoiFqNhQw6KRFE0Uu67sRUtThoiIkBAAZhE7SxQkyypOZM9czKsGuJ4qA+IPLSxMR3SvwG4NjM629uqG3iRtWt8JplcLz1mKLzy2MA5vAjyTo9ZmfMPBaH2W0bNWsj8GfYRnGgATVSsB0wAeSaBoZfZypJeSr1KjSzLsvZjmj2OtsPRVkqUKutDsVu7CSqeiqXvqwdBmAnagMndr9Ipwayf5knzMh4W6Zs8WeaaWX5hc1XG3yo2mdDmaTX1gWlqfFbgvpj25UprbndHXaQP1o6TxjuosFzPHozN0GMI7F6bZbWr7cPd7PogCjSiKcM6AALzMJjzHQawLDGdvSEs9IZQqQYfGEXdp6Cw8VFIckEdpBR4nX+IHTn1OkJRmTs3lgnV+38uTRJU2BEEi-+Bhh2FBb0QSggVg6nQdgLAAEkEWhKk-9RGAlDISoRBUDwhIJNOgohR6mGhMYUgMpiQAAZBIABZKh8mKAg5BKC5ByDANsYEQA)
