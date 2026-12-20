# Compare the browser's Explore model with the original R implementation.
root <- getwd()
setwd("shiny_app")
source("R/engine.R")
set.seed(2026)
cases <- lapply(1:128, function(i) {
  input <- list(n2=sample(1:30,1), eta=sample(1:10,1)/100, gv=sample(0:20,1)/20,
    ga=sample(0:20,1)/20, c=sample(c(0,1e-6,-.01,.01),1),
    change=c("none","prevent","remove","supply")[(i-1)%%4+1],
    rule=c("sigmoid","threshold")[(i-1)%/%4%%2+1],
    gamma=sample(2:32,1)/2, theta=sample(0:20,1)/20)
  result <- with(input,run_inquiry(settings_with(n_compound=n2, eta=eta,
    g_V=gv, g_alpha=ga, c_offset=c, change=change)))
  p <- function(x) response_prob(x$V[1:10],input$rule,input$gamma,input$theta)
  list(input=input, rw=result$rw$gap, adaptive=result$adaptive$gap,
       B=result$adaptive$B$V,D=result$adaptive$D$V,
       rateB=result$adaptive$B$rate,rateD=result$adaptive$D$rate,
       resp=p(result$adaptive$D)-p(result$adaptive$B),
       rwResp=p(result$rw$D)-p(result$rw$B))
})
setwd(root)
data <- tempfile(fileext=".json")
jsonlite::write_json(cases,data,digits=16,auto_unbox=TRUE)
stopifnot(system2("node",c("web/verify.mjs",shQuote(data)))==0L)
