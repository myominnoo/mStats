# Epidemiology: printed output from Stata's [R] Epitab and [R] dstdize.

row_of <- function(x, measure) x$table[x$table$measure == measure, ]
numbers <- function(x, measure) {
  r <- row_of(x, measure)
  c(r$estimate, r$lower, r$upper)
}
all_rows <- function(x) {
  as.vector(t(as.matrix(x$table[c("estimate", "lower", "upper")])))
}

block("iri-1", "iri", "[R] Epitab, example 1", {
  x <- iri(41, 15, 28010, 19017)
  stata("IRD", c(".000675", ".0000749", ".0012751"),
        numbers(x, "Inc. rate diff."))
  stata("IRR", c("1.855759", "1.005684", "3.6093"),
        numbers(x, "Inc. rate ratio"))
  stata("AFE", c(".4611368", ".0056519", ".722938"),
        numbers(x, "Attr. frac. ex."))
  stata("AFP", ".337618", row_of(x, "Attr. frac. pop")$estimate)
  stata("mid-p", c("0.9823", "0.0177", "0.0355"),
        unlist(x$stats[c("p_lower", "p_upper", "p")]))
  y <- iri(41, 15, 28010, 19017, exact = TRUE)
  stata("exact p", c("0.9884", "0.0238", "0.0477"),
        unlist(y$stats[c("p_lower", "p_upper", "p")]))
  z <- iri(15, 41, 19017, 28010)
  stata("PFE", c(".4611368", ".0056519", ".722938"),
        numbers(z, "Prev. frac. ex."))
  stata("PFP", ".1864767", row_of(z, "Prev. frac. pop")$estimate)
})

block("ir-1", "ir", "[R] Epitab, examples 2 and 3", {
  for (name in c("irxmpl", "irxmpl2", "irxmpl3")) {
    d <- stata_data(name)
    x <- ir(d, cases, exposed, time)
    # these files code the 41 cases as unexposed, so the printed values to
    # match are those of `iri 15 41 19017 28010`
    if (name != "irxmpl3") {
      stata(paste(name, "IRR"), c(".5388632", ".277062", ".9943481"),
            numbers(x, "Inc. rate ratio"))
    }
  }
  d <- stata_data("rm")
  x <- ir(d, deaths, male, pyears, by = age)
  stata("strata", c("1.570844", ".6489373", "3.952809", "1.485862",
                    "1.100305", "1.99584", "1.099794", ".831437", "1.449306",
                    "1.49571", "1.141183", "1.960377"), all_rows(x))
  stata("M-H weights", c("4.712465", "35.95147"), x$table$weight[1:2])
  stata("homogeneity", c("0.02", "0.8992"), unlist(x$stats[c("chi2", "p")]))
})

block("ir-2", "ir", "[R] Epitab, examples 4 and 5", {
  d <- stata_data("dollhill3")
  x <- ir(d, deaths, smokes, pyears, by = agecat, level = 90)
  stata("M-H", c("1.424682", "1.194375", "1.699399"),
        numbers(x, "M-H combined"))
  stata("crude", c("1.719823", "1.437544", "2.0688"), numbers(x, "Crude"))
  stata("homogeneity", c("10.41", "0.0340"), unlist(x$stats[c("chi2", "p")]))
  x <- ir(d, deaths, smokes, pyears, by = agecat, level = 90,
          standard = "istandard", pool = TRUE)
  stata("pooled", c("1.355343", "1.134356", "1.619382"),
        numbers(x, "Pooled (direct)"))
  stata("I. standardized", c("1.417609", "1.186541", "1.693676"),
        numbers(x, "I. standardized"))
  stata("homogeneity (direct)", c("10.20", "0.0372"),
        unlist(x$stats[c("chi2", "p")]))
  x <- ir(d, deaths, smokes, pyears, by = agecat, level = 90,
          standard = "istandard", ird = TRUE)
  stata("IRD strata 1", c(".0005042", ".0002877", ".0007206"),
        c(x$table$estimate[1], x$table$lower[1], x$table$upper[1]))
  stata("IRD crude", c(".0018537", ".001342", ".0023654"),
        numbers(x, "Crude"))
  stata("IRD standardized", c(".0013047", ".000712", ".0018974"),
        numbers(x, "I. standardized"))
  d$conswgt <- 1
  x <- ir(d, deaths, smokes, pyears, by = agecat, standard = "conswgt")
  stata("equal weights", c("1.155026", ".9006199", "1.481295"),
        numbers(x, "Standardized"))
})

block("csi-1", "csi", "[R] Epitab, example 6", {
  x <- csi(7, 12, 9, 2, or = TRUE, exact = TRUE)
  stata("RD", c("-.4196429", "-.7240828", "-.1152029"),
        numbers(x, "Risk difference"))
  stata("RR", c(".5104167", ".2814332", ".9257086"), numbers(x, "Risk ratio"))
  stata("PFE", c(".4895833", ".0742914", ".7185668"),
        numbers(x, "Prev. frac. ex."))
  stata("PFP", ".2611111", row_of(x, "Prev. frac. pop")$estimate)
  stata("OR Cornfield", c(".1296296", ".0246233", ".7180882"),
        numbers(x, "Odds ratio"))
  stata("Fisher", c("0.0212", "0.0259"),
        unlist(x$stats[c("p_exact_one_sided", "p_exact")]))
  y <- csi(618, 422, 4597, 67093)
  stata("RD large", c(".1122539", ".1034617", ".121046"),
        numbers(y, "Risk difference"))
  stata("RR large", c("18.95929", "16.80661", "21.38769"),
        numbers(y, "Risk ratio"))
  stata("AFP", ".5628883", row_of(y, "Attr. frac. pop")$estimate)
  stata("chi2", "4327.92", y$stats$chi2)
})

block("cs-1", "cs", "[R] Epitab, examples 8 and 9", {
  d <- stata_data("ugdp")
  x <- cs(d, case, exposed, by = age, weight = pop)
  stata("RR strata", c("1.811321", ".6112044", "5.367898", "1.192602",
                       ".6712664", "2.11883", "1.435574", ".8510221",
                       "2.421645", "1.325555", ".797907", "2.202132"),
        all_rows(x))
  stata("homogeneity", c("0.447", "0.5037"), unlist(x$stats[c("chi2", "p")]))
  x <- cs(d, case, exposed, by = age, weight = pop, or = TRUE)
  stata("OR strata", c("1.877551", ".6238165", "5.637046", "1.248355",
                       ".6112772", "2.547411", "1.510673", ".8381198",
                       "2.722012", "1.403149", ".7625152", "2.582015"),
        all_rows(x))
  stata("OR tests", c("0.347", "1.19"), x$stats$chi2)
  x <- cs(d, case, exposed, by = age, weight = pop, standard = "istandard")
  stata("I. standardized RR", c("1.312122", ".7889772", "2.182147"),
        numbers(x, "I. standardized"))
  d$wgt <- 1
  x <- cs(d, case, exposed, by = age, weight = pop, standard = "wgt")
  stata("standardized RR", c("1.304737", ".7844994", "2.169967"),
        numbers(x, "Standardized"))
  x <- cs(d, case, exposed, by = age, weight = pop, standard = "wgt",
          rd = TRUE)
  stata("standardized RD", c(".0350298", "-.0311837", ".1012432"),
        numbers(x, "Standardized"))
  stata("RD crude", c(".0446198", "-.0192936", ".1085332"),
        numbers(x, "Crude"))
})

block("cci-1", "cci", "[R] Epitab, example 10", {
  x <- cci(4, 386, 4, 1250, level = 90)
  stata("OR exact", c("3.238342", ".7698467", "13.59664"),
        numbers(x, "Odds ratio"))
  stata("AFE", c(".6912", "-.2989599", ".9264524"),
        numbers(x, "Attr. frac. ex."))
  stata("AFP", ".0070892", row_of(x, "Attr. frac. pop")$estimate)
  stata("chi2", c("3.07", "0.0799"), unlist(x$stats[c("chi2", "p")]))
  y <- cci(4, 386, 4, 1250, level = 90, exact = TRUE)
  stata("Fisher", c("0.0964", "0.0964"),
        unlist(y$stats[c("p_exact_one_sided", "p_exact")]))
  w <- cci(4, 386, 4, 1250, level = 90, woolf = TRUE)
  stata("Woolf limits", c("1.01", "10.40"),
        numbers(w, "Odds ratio")[2:3])
  k <- cci(4, 386, 4, 1250, level = 90, cornfield = TRUE)
  stata("Cornfield limits", c("1.07", "9.83"), numbers(k, "Odds ratio")[2:3])
})

block("cc-1", "cc", "[R] Epitab, examples 12 and 16", {
  d <- stata_data("downs")
  x <- cc(d, case, exposed, by = age, weight = pop, woolf = TRUE)
  stata("Woolf strata", c("3.394231", ".9048403", "12.73242", "5.733333",
                          ".5016418", "65.52706", "3.501529", "1.110362",
                          "11.04208", "3.781172", "1.18734", "12.04142"),
        all_rows(x))
  stata("tests", c("0.14", "5.81"), x$stats$chi2)
  stata("p", c("0.7105", "0.0159"), x$stats$p)
  x <- cc(d, case, exposed, by = age, weight = pop, standard = "istandard",
          pool = TRUE)
  stata("exact strata", c("3.394231", ".5812415", "13.87412"),
        c(x$table$estimate[1], x$table$lower[1], x$table$upper[1]))
  stata("pooled", c("3.824166", "1.196437", "12.22316"),
        numbers(x, "Pooled (direct)"))
  stata("I. standardized", c("3.779749", "1.180566", "12.10141"),
        numbers(x, "I. standardized"))
  x <- cc(d, case, exposed, by = age, weight = pop, standard = "estandard")
  stata("E. standardized", c("3.979006", "1.176096", "13.46191"),
        numbers(x, "E. standardized"))
  d$wgt <- 1
  x <- cc(d, case, exposed, by = age, weight = pop, standard = "wgt")
  stata("standardized", c("5.275104", ".6233794", "44.6385"),
        numbers(x, "Standardized"))
})

block("mcci-1", "mcci", "[R] Epitab, example 17", {
  x <- mcci(8, 8, 3, 8)
  stata("McNemar", c("2.27", "0.1317", "0.2266"),
        unlist(x$stats[c("chi2", "p", "p_exact")]))
  stata("difference", c(".1851852", "-.0822542", ".4526246"),
        numbers(x, "difference"))
  stata("ratio", c("1.454545", ".891101", "2.374257"), numbers(x, "ratio"))
  stata("rel. diff.", c(".3125", "-.0243688", ".6493688"),
        numbers(x, "rel. diff."))
  stata("odds ratio", c("2.666667", ".6400364", "15.6064"),
        numbers(x, "odds ratio"))
})

block("tabodds-1", "tabodds", "[R] Epitab, examples 13 and 14", {
  d <- stata_data("bdesop")
  x <- tabodds(d, case, alcohol, weight = freq)
  stata("odds", c("0.07513", "0.26786", "0.58621", "2.04545"), x$table$odds)
  stata("lower", c("0.05151", "0.20760", "0.41489", "1.22843"), x$table$lower)
  stata("upper", c("0.10957", "0.34560", "0.82826", "3.40587"), x$table$upper)
  stata("tests", c("158.79", "152.97"), x$stats$chi2)
  x <- tabodds(d, case, tobacco, weight = freq)
  stata("tobacco tests", c("29.33", "26.93"), x$stats$chi2)
  x <- tabodds(d, case, alcohol, weight = freq, or = TRUE)
  stata("OR", c("3.565271", "7.802616", "27.225705"), x$table$odds_ratio[-1])
  stata("OR chi2", c("32.70", "75.03", "160.41"), x$table$chi2[-1])
  stata("OR lower", c("2.237981", "4.497054", "12.507808"),
        x$table$lower[-1])
  stata("OR upper", c("5.679744", "13.537932", "59.262107"),
        x$table$upper[-1])
  x <- tabodds(d, case, alcohol, weight = freq, adjust = agegrp)
  stata("adjusted OR", c("4.268155", "8.018305", "28.570426"),
        x$table$odds_ratio[-1])
  stata("adjusted chi2", c("37.36", "59.30", "139.70"), x$table$chi2[-1])
  stata("adjusted lower", c("2.570025", "4.266893", "12.146409"),
        x$table$lower[-1])
  stata("adjusted upper", c("7.088314", "15.067922", "67.202514"),
        x$table$upper[-1])
  stata("adjusted trend", "135.09", x$stats$chi2)
})

block("mhodds-1", "mhodds", "[R] Epitab, example 15", {
  d <- stata_data("bdesop")
  x <- mhodds(d, case, alcohol, agegrp, weight = freq)
  stata("trend OR", c("2.845895", "135.09", "2.385749", "3.394792"),
        unlist(x$table[c("odds_ratio", "chi2", "lower", "upper")]))
  x <- mhodds(d, case, alcohol, agegrp, by = tobacco, weight = freq)
  stata("by tobacco OR", c("3.579667", "2.303580", "2.364135", "2.217946",
                           "2.751236"), x$table$odds_ratio)
  stata("by tobacco chi2", c("75.95", "25.77", "13.27", "8.84", "118.37"),
        x$table$chi2)
  stata("by tobacco lower", c("2.68710", "1.66913", "1.48810", "1.31184",
                              "2.292705"), x$table$lower)
  stata("homogeneity", c("5.46", "0.1409"), unlist(x$stats[c("chi2", "p")]))
  d$alctob <- egen(d, g = group(alcohol, tobacco))$g
  x <- mhodds(d, case, alctob, weight = freq, compare = c(16, 1))
  stata("compare", c("93.333333", "103.21", "14.766136", "589.938431"),
        unlist(x$table[c("odds_ratio", "chi2", "lower", "upper")]))
})

block("dstdize-1", "dstdize", "[R] dstdize, example 1", {
  d <- stata_data("mortality")
  std <- stata_data("1962")
  names(d)[names(d) == "population"] <- "pop"
  names(std)[names(std) == "population"] <- "pop"
  x <- dstdize(d, deaths, pop, age_category, by = nation, using = std)
  m <- x$table[match(c("Panama", "Sweden"), x$table$population), ]
  stata("crude", c("0.007238", "0.009813"), m$crude)
  stata("adjusted", c("0.016141", "0.015346"), m$adjusted)
  stata("lower", c("0.015645", "0.015235"), m$lower)
  stata("upper", c("0.016637", "0.015457"), m$upper)
  stata("adjusted cases", c("17,351.2", "115,032.5"), m$adjusted_cases)
})

block("istdize-1", "istdize", "[R] dstdize, example 3", {
  d <- stata_data("kahn")
  std <- stata_data("popkahn")
  names(d)[names(d) == "population"] <- "pop"
  names(std)[names(std) == "population"] <- "pop"
  x <- istdize(d, death, pop, age, using = std, popvars = c("deaths", "pop"),
               by = state)
  stata("expected", c("178,078.73", "10,515.67"), x$table$expected)
  stata("SMR", c("0.934", "1.051"), x$table$smr)
  stata("SMR lower", c("0.929290", "1.031405"), x$table$smr_lower)
  stata("SMR upper", c("0.938271", "1.070688"), x$table$smr_upper)
  stata("adjusted", c("0.008824", "0.009931"), x$table$adjusted)
  stata("lower", c("0.008782", "0.009747"), x$table$lower)
  stata("upper", c("0.008866", "0.010118"), x$table$upper)
})
