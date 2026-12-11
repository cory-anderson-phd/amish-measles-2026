# Public statements on who fell ill

s <- "Statements"
articles   <- read.csv("data/articles.csv", encoding = "UTF-8")
codes      <- c("Mainly Plain Anabaptist", "Partly Plain Anabaptist", "Mixed", "Not Plain Anabaptist", "Not collected or declined")
statements <- subset(articles, code %in% codes)
statements$code <- factor(statements$code, codes)

keep(s, "Statements", nrow(statements))
keep(s, paste("Coded:", codes), as.vector(table(statements$code)))
keep(s, "On who fell ill", sum(statements$code != codes[5]))
keep(s, "From Plain-People-in-the-News", sum(statements$found_in != "Web searches"))
keep(s, "From web searches only", sum(statements$found_in == "Web searches"))

# Extended Data Table 5
write.csv(addmargins(table(statements$state, statements$code)) |> as.data.frame.matrix(),
          "output/extended_data_table_5.csv")
