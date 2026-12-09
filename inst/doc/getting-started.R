## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7, fig.height = 4.2, dpi = 90)

## -----------------------------------------------------------------------------
library(WeGrowHealthR)
head(growdat)

## -----------------------------------------------------------------------------
gd <- wgh_data(growdat, id = "pid", sex = "sex", dob = "dob", date = "examdate",
               height = "height", weight = "weight", site = "site")
gd
head(gd$data)

## -----------------------------------------------------------------------------
clinic <- data.frame(
  child = c("A", "A", "B"), gender = c("F", "F", "M"),
  birth = c("03/02/2015", "03/02/2015", "21/11/2012"),
  visit = c("10/09/2021", "12/09/2022", "15/09/2021"),
  ht = c(121.5, 127.0, 134.2), wt = c(23.1, 26.4, 31.0))
wgh_data(clinic, id = "child", sex = "gender", dob = "birth", date = "visit",
         height = "ht", weight = "wt", date_format = "%d/%m/%Y")$data

## -----------------------------------------------------------------------------
gd2 <- wgh_data(growdat, id = "pid", sex = "sex", age = "age", height = "height",
                weight = "weight", site = "site", year = "yearvisit")
wgh_map(gd2)

## -----------------------------------------------------------------------------
clean <- wgh_clean(growdat_raw)
attr(clean, "cleaning_log")

## -----------------------------------------------------------------------------
z_who <- wgh_add_zscores(growdat[1:5, c("pid", "sex", "age", "height", "weight", "bmi")],
                         percentiles = TRUE)
z_who[, c("pid", "age", "haz", "haz_pct", "baz", "baz_pct")]
z_cdc <- wgh_add_zscores(growdat[1:5, c("pid", "sex", "age", "height", "weight", "bmi")],
                         reference = "cdc")
z_cdc[, c("pid", "age", "haz", "baz")]

## -----------------------------------------------------------------------------
wgh_zscore(130, age = 9, sex = "Female", indicator = "hfa")
wgh_zscore(130, age = 9, sex = "Female", indicator = "hfa", reference = "cdc")
wgh_compare_references(c(22, 28), age = c(10, 15), sex = "Male", indicator = "bfa")

## -----------------------------------------------------------------------------
cl <- wgh_classify(growdat)
table(cl$bmi_status[cl$age >= 5], cl$sex[cl$age >= 5])
cl_cdc <- wgh_classify(growdat[growdat$age >= 2, ], system = "cdc")
table(cl_cdc$bmi_status, cl_cdc$sex)

## -----------------------------------------------------------------------------
older <- cl[cl$age >= 5, ]
wgh_prevalence(older, "bmi_status", by = "sex", method = "sison_glaz")
pv <- wgh_prevalence(older, "overweight_obesity", by = c("sex", "yearvisit"))
head(pv)

## -----------------------------------------------------------------------------
wgh_trend_test(older, "overweight_obesity", "yearvisit", by = "sex")

## ----fig.alt = "Overweight or obesity prevalence by year and sex"-------------
wgh_plot_prevalence(pv)

## ----fig.alt = "WHO height-for-age percentiles with one girl's measurements"----
girl <- growdat$pid[growdat$sex == "Female"][1]
wgh_plot_growth_chart(growdat, ids = girl)

## ----fig.alt = "WHO height-for-age SD curves with one girl's measurements"----
wgh_plot_growth_chart(growdat, ids = girl, lines = "sd")

## ----fig.alt = "CDC BMI-for-age percentiles with a shaded band"---------------
wgh_plot_growth_chart(growdat, ids = girl, indicator = "bfa", reference = "cdc",
                      centiles = c(5, 50, 85, 95), band = TRUE)

## ----fig.alt = "Three girls on one chart"-------------------------------------
three <- unique(growdat$pid[growdat$sex == "Female"])[1:3]
wgh_plot_growth_chart(growdat, ids = three, child_colour = NULL, age_range = c(2, 14))

## ----fig.alt = "The prevalence plot restyled"---------------------------------
wgh_plot_prevalence(pv, title = "Overweight or obesity, 5 to 18 years",
                    palette = c(Male = "black", Female = "grey55"),
                    show_ci = FALSE, y_limits = c(0, 50), base_size = 12, legend = "right")

## ----eval = FALSE-------------------------------------------------------------
# opts <- wgh_plot_options(base_size = 9, legend = "none")
# do.call(wgh_plot_prevalence, c(list(pv), opts))

## -----------------------------------------------------------------------------
fl <- wgh_sample_flow(growdat,
  "Ages 5 to 18" = ~ age >= 5 & age <= 18.5,
  "At least 3 visits" = wgh_min_visits(3))
fl

## ----fig.alt = "Children retained at each step by site"-----------------------
plot(fl)

## -----------------------------------------------------------------------------
old <- wgh_config("dev")
wgh_opt("B")

## -----------------------------------------------------------------------------
rep <- wgh_flow_malnutrition_trends(growdat, mode = "dev")
rep

## ----eval = FALSE-------------------------------------------------------------
# rep$tables$prevalence_by_year        # a table
# plot(rep, "fig_trends", base_size = 13)       # a figure, restyled
# wgh_export(rep, "malnutrition_results")       # Excel workbook, TIFF and PDF figures

## ----include = FALSE----------------------------------------------------------
wgh_config(old)

