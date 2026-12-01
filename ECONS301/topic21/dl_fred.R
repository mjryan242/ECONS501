options(timeout=25)
library(httr)
r <- GET("https://fred.stlouisfed.org/graph/fredgraph.csv?id=GFDGDPA188S",
         user_agent("Mozilla/5.0"))
cat("Status:", status_code(r), "\n")
if (status_code(r) == 200) {
  d <- read.csv(text=content(r, "text"))
  cat("Rows:", nrow(d), "\n")
  write.csv(d, "us_debt_gdp.csv", row.names=FALSE)
  cat("Saved\n")
}
