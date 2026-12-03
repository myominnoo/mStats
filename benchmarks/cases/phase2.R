# Managing data: results printed in Stata's data-management manual.

block("duplicates-1", "duplicates", "[D] duplicates, example 1", {
  d <- stata_data("dupxmpl")
  x <- duplicates(d)$table
  stata("copies", c("1", "2"), x$copies)
  stata("observations", c("198", "4"), x$observations)
  stata("surplus", c("0", "2"), x$surplus)
  stata("dropped", "200", nrow(duplicates(d, action = "drop")))
})

block("collapse-1", "collapse_data", "[D] collapse, examples", {
  d <- stata_data("college")
  rows <- d[rep(seq_len(nrow(d)), d$number), ]
  x <- collapse_data(dplyr::group_by(rows, year), gpa = mean(gpa), hour = mean(hour))
  stata("gpa", c("2.788889", "2.991667", "3.233333", "3.257143"),
        single(x$gpa))
  stata("hour", c("29.44444", "31.83333", "32.11111", "31.71428"),
        single(x$hour))
})

block("egen-1", "egen", "[D] egen, examples", {
  d <- stata_data("egenxmpl1")
  x <- egen(d, y = mean(x), g = group(x))
  stata("mean", "3", x$y[1])
  stata("group", c("1", "4", "2", "4", "3"), x$g[1:5])
  e <- data.frame(a = 1:5)
  stata("total", "15", egen(e, s = total(a))$s[1])
})

block("reshape-1", "reshape_long", "[D] reshape, example 1", {
  d <- stata_data("reshape1")
  long <- reshape_long(d, c("inc", "ue"), i = id, j = "year")
  stata("size", c("9", "5"), c(nrow(long), ncol(long)))
  stata("income", c("5000", "5500", "6000", "2000", "2200", "3300", "3000",
                    "2000", "1000"), long$inc)
  stata("year", c("80", "81", "82"), long$year[1:3])
  wide <- reshape_wide(long, c("inc", "ue"), i = id, j = year)
  for (name in c("inc80", "ue82", "sex")) {
    same_as(paste("round trip", name), as.numeric(d[[name]]),
            as.numeric(wide[[name]]))
  }
})

block("merge-1", "merge_data", "[D] merge, introductory examples", {
  master <- data.frame(id = c(1, 2, 5), age = c(22, 56, 17))
  using <- data.frame(id = c(1, 2, 4), wgt = c(130, 180, 110))
  x <- merge_data(master, using, by = id, report = FALSE)
  x <- x[order(x$id), ]
  same_as("ids", c(1, 2, 4, 5), x$id)
  same_as("age", c(22, 56, NA, 17), x$age)
  same_as("weight", c(130, 180, 110, NA), x$wgt)
  same_as("match codes", c(3, 3, 2, 1), as.numeric(x$`_merge`))
})

block("append-1", "append_data", "[D] append, example 1", {
  odd <- data.frame(number = 1:5, odd = c(1, 3, 5, 7, 9))
  even <- data.frame(number = 6:8, even = c(12, 14, 16))
  x <- append_data(odd, even)
  same_as("numbers", 1:8, x$number)
  same_as("odd", c(1, 3, 5, 7, 9, NA, NA, NA), x$odd)
  same_as("even", c(NA, NA, NA, NA, NA, 12, 14, 16), x$even)
})

block("encode-1", "encode", "[D] encode, example 1", {
  d <- stata_data("hbp2")
  x <- encode(d, sex, generate = "gender")
  fit <- regress(x, hbp, gender, race, age_grp)
  stata("model after encode", c("1121", "15.15", "0.0391", ".21027"),
        unlist(fit$stats[c("n", "f", "r2", "root_mse")]))
  stata("gender", c(".0394747", ".0130022"),
        unlist(fit$table[fit$table$term == "gender", c("estimate", "se")]))
})

block("recode-1", "recode_vars", "[D] recode syntax; expected values by hand", {
  d <- data.frame(item = 1:7)
  x <- recode_vars(d, item, rules = c("1 2 = 1", "3 = 2", "4/7 = 3"),
                   generate = "ritem")
  same_as("recoded", c(1, 1, 2, 3, 3, 3, 3), x$ritem)
})
