# Run from the repository root with Rscript web/build.R path/to/output.
dest <- commandArgs(TRUE)[1]
dir.create(dest,recursive=TRUE,showWarnings=FALSE)
dest <- normalizePath(dest)
root <- getwd()
setwd("shiny_app")
suppressPackageStartupMessages({library(shiny); library(bslib); library(ggplot2)})
for(file in list.files("R",pattern="[.]R$",full.names=TRUE)) source(file)
source("app.R")
html <- function(x) as.character(htmltools::renderTags(x)$html)
save_data <- function(obj,filename) jsonlite::write_json(obj,file.path(dest,filename),auto_unbox=TRUE,null="null",digits=14)
body <- html(ui)
# Capture each of the app's original render and feedback functions. Only
# evaluate them after their inputs have been supplied.
input <- new.env(parent=emptyenv())
output <- new.env(parent=emptyenv())
answers <- new.env(parent=emptyenv())
events <- new.env(parent=emptyenv())
questions <- new.env(parent=emptyenv())
flags <- new.env(parent=emptyenv())
lazy <- function(expr) {code <- substitute(expr); env <- parent.frame(); function() eval(code,env)}
renderUI <- renderPlot <- reactive <- lazy
reactiveVal <- function(value) {force(value);function(x) {if(missing(x))return(value); value <<- x}}
observeEvent <- function(eventExpr, handlerExpr, ...) {
  expr <- substitute(eventExpr); env <- parent.frame()
  id <- if(expr[[1]]==as.name("$"))as.character(expr[[3]]) else eval(expr[[3]],env)
  code <- substitute(handlerExpr)
  events[[id]] <- function() eval(code,env)
}
flag <- function(id,f) flags[[id]] <- f
notes <- list()
add_note <- function(...) {entry <- note(...);entry$time <- NULL;notes[[length(notes)+1]] <<- entry}
original_ask <- ask_server
ask_server <- function(id,input,output,answers,items,reason=NULL,button="Save my answer",
                       feedback=function(a)NULL,on_submit=function(a)NULL,reason_required=FALSE){
  questions[[id]] <- list(keys=vapply(items,function(x)x$name,""), options=lapply(items,function(x)names(x$choices)),required=reason_required,reason=!is.null(reason))
  original_ask(id,input,output,answers,items,reason,button,feedback,on_submit,reason_required)
}
for (what in c("rule","explanations","assumptions","behavior","measurement"))
  get(paste0(what,"_server"))(input,output,answers,add_note)
exp_app <- experiment_server(input,output,answers,add_note,flag)
invisible(shared_server(input,output,answers,add_note,flag,exp_app))
invisible(explore_server(input,output,NULL))
get_html <- function(id) html(output[[id]]())
set_input <- function(...) list2env(list(...), input)
set_input(t1_trial=12,ga=.5,gv=.5,n3_compound=10,n3_eta=.05,r3_c="0",r3_rule="proportional",
          t_model="adaptive",t_k=1,q4_try_rule="sigmoid",q4_try_q=1,x_n2=10,x_eta=.05,
          x_change="none",x_c="0",x_gv=0,x_ga=1,x_rule="sigmoid",x_gamma=8,x_theta=.5)
designs <- expand.grid(set=names(set_labels),n=c("40","160"),rec=c("late","early","full"),stringsAsFactors=FALSE)
key <- function(...) paste(...,sep="-")
select_case <- function(i) {
  a <- as.list(designs[i,])
  answers$e_design <- a
  input$e_design_set <- a$set
  key(a$set,a$n,a$rec)
}
for(id in ls(questions)) answers[[id]] <- list(ok=TRUE)
# Plot files are requested only when the corresponding figure becomes visible.
plots <- list()
plot_at <- function(id, suffix="", ...) {
  filename <- paste0(id,suffix,".png")
  plots[[filename]] <<- list(id=id,settings=list(...))
}
for(id in c("p1_values","p_cont_curves","p_cont_gap","p2_curves","p2_gap","p3_runs","p4_differences","p_ddm")) plot_at(id)
for(i in 1:20)plot_at("p1_error",i,t1_trial=i)
for(i in 0:20) {
  plot_at("p3_ga",i,ga=i/20)
  plot_at("p3_gap",i,gv=i/20)
  plot_at("p3_grid",i,gv=i/20)
}
for(i in 1:20)for(j in 1:5)plot_at("p3_training",key(i,j),n3_compound=i,n3_eta=j/100)
for(rule in names(rule_names))for(offset in c("0","1e-6","0.01"))
  plot_at("p3_rule",key(rule,offset),r3_rule=rule,r3_c=offset)
for(i in 0:1)plot_at("p4_functions",i,full=i)
for(i in seq_len(nrow(designs)))
  for(id in c("e_records","e_participants","e_contrast","e_scores","f_scores_zero","f_contrast_truth"))
    plot_at(id,select_case(i),design=i)
draw <- function(file) {
  job <- plots[[file]]
  opts <- job$settings
  if(!is.null(opts$design))select_case(opts$design)
  answers$q4b <- if(!identical(opts$full,0L)) list(ok=TRUE)
  list2env(opts,input)
  p <- output[[job$id]]()
  height <- switch(job$id,e_scores=170,f_scores_zero=170,e_participants=340,p1_values=330,
                   e_records=330,p1_error=260,e_contrast=260,f_contrast_truth=260,p4_functions=320,
                   p_cont_gap=260,p2_gap=280,p3_ga=280,p3_gap=280,p3_grid=280,p3_training=280,p3_rule=280,300)
  path <- file.path(dest,"plots",file)
  ragg::agg_png(path,width=1440,height=height*2,res=192)
  tryCatch(print(p),finally=dev.off())
  file
}
if(Sys.getenv("SKIP_PLOTS")!="1") {
  dir.create(file.path(dest,"plots"),showWarnings=FALSE)
  results <- lapply(names(plots),draw)
  stopifnot(identical(unlist(results),names(plots)))
  message("Exported ",length(plots)," figures")
}

# Precompute feedback with the actual R handlers. A marker stands for the
# reader's free text. The browser only inserts that text into text nodes.
marker <- "WRITTEN_REASON"
collect_notes <- function() { n <- notes; notes <<- list(); n }
named_map <- function(ids,fn) setNames(lapply(ids,fn),ids)
outputs <- function(ids) named_map(ids,get_html)
question_set <- function(ids) {
  named_map(ids,function(id) {
    q <- questions[[id]]
    answers[[id]] <- NULL
    form <- get_html(id)
    grid <- if(length(q$options))expand.grid(q$options,stringsAsFactors=FALSE) else data.frame(dummy="")
    choices <- list()
    for(i in seq_len(nrow(grid))) {
      answers[[id]] <- NULL
      row <- unname(unlist(grid[i,]))
      if(length(q$keys))for(k in seq_along(q$keys))input[[paste0(id,"_",q$keys[k])]] <- row[k]
      input[[paste0(id,"_reason")]] <- if(q$reason)marker else ""
      events[[paste0(id,"_go")]]()
      stopifnot(!is.null(answers[[id]]))
      answer <- list(html=get_html(id),notes=collect_notes())
      if(id=="q1a") {
        events$q1b()
        answer$extra <- get_html("q1a_result")
        answer$later <- collect_notes()
      }
      if(id=="q3b") {
        answers$q3d <- NULL
        answer$extra <- get_html("q3d_claim")
      }
      choices[[if(length(q$keys))paste(row,collapse="|") else "written"]] <- answer
    }
    list(keys=I(q$keys),form=form,required=q$required,answers=choices)
  })
}
all_ids <- ls(questions)
design_ids <- c("e1","e2","e3","e4","f1","f2","f3","f4")
common <- question_set(setdiff(all_ids,c("q3d","e_design",design_ids)))
initial <- outputs(c("first_trials","trained_table","ddm_table","ddm_text","x3_prompt","cmp"))
# Step 2's second comparison is not offered until the previous one is checked.
env2 <- environment(output$cmp)$env
comparison <- named_map(names(env2$cmp_choices),function(ch){
  env2$cmp_tries(list());env2$cmp_picking(TRUE)
  set_input(cmp_choice_1=ch,cmp_reason_1=marker)
  events$cmp_go_1()
  first <- list(html=get_html("cmp"),notes=collect_notes())
  if(ch!="pear")for(v in c("yes","no")){
    env2$cmp_tries(list(list(choice=ch,reason=marker,verdict=NULL)))
    input[[paste0("cmp_tells_",ch)]] <- v
    events[[paste0("cmp_check_",ch)]]()
    first[[v]] <- list(html=get_html("cmp"),notes=collect_notes())
  }
  first
})
# Controls with discrete settings use the corresponding unrounded R results.
trials <- named_map(1:20,function(i){input$t1_trial <- i;get_html("t1_table")})
pear <- list()
for(m in c("adaptive","rw"))for(i in 1:10){
  set_input(t_model=m,t_k=i)
  pear[[key(m,i)]] <- outputs(c("trial_table","trial_note"))
}
carry <- named_map(0:20,function(i){
  set_input(ga=i/20,gv=i/20)
  outputs(c("ga_text","gv_text"))
})
revisions <- list()
for(cl in c("support","depends","none")) {
  answers$q3b <- list(claim=cl)
  for(i in 0:20){
    input$gv <- i/20
    revisions[[key(cl,i)]] <- question_set("q3d")$q3d
  }
}
training <- rules <- tries <- list()
for(i in 1:20)for(j in 1:5){
  set_input(n3_compound=i,n3_eta=j/100)
  training[[key(i,j)]] <- get_html("n3_text")
}
for(rule in names(rule_names))for(offset in c("0","1e-6","0.01")){
  set_input(r3_rule=rule,r3_c=offset)
  rules[[key(rule,offset)]] <- get_html("r3_text")
}
answers$q4b <- NULL
initial$resp_table <- get_html("resp_table")
answers$q4b <- list(ok=TRUE)
initial$full_table <- get_html("resp_table")
for(rule in c("sigmoid","threshold"))for(i in 1:10){
  set_input(q4_try_rule=rule,q4_try_q=i)
  environment(output$q4_tries)$env$q4_tries(list())
  events$q4_try_go()
  tries[[key(rule,i)]] <- list(html=get_html("q4_tries"),notes=collect_notes())
}
# The case and the recording schedule determine which questions can be asked.
answers$e_design <- NULL
initial$e_case <- get_html("e_case")
design_choice <- named_map(names(set_labels),function(label) {
  input$e_design_set <- label
  question_set("e_design")$e_design
})
for(i in seq_len(nrow(designs))){
  label <- select_case(i)
  visible <- !is.null(cases[[answers$e_design$set]][[answers$e_design$n]]$designs[[answers$e_design$rec]]$first)
  forms <- question_set(if(visible)design_ids else setdiff(design_ids,"f3"))
  answers$f5 <- NULL
  parts <- outputs(c("e_case","e_design_line","e_effect","e_contrast_text","e_scores_text","e_rates",
                     "f1_result","f1_rates","f_first","f3_box","f_truth","f_check_rates","f5"))
  # Statement explanations are independent; assemble the selected subset at runtime.
  input$f5_pick <- character()
  events$f5_go()
  unchecked <- get_html("f5")
  no <- collect_notes()
  answers$f5 <- list(picked=as.character(1:5))
  save_data(list(parts=parts,forms=forms,hasFirst=visible,
    selected=get_html("f5"),unselected=unchecked,notes=no),paste0(label,".json"))
}
explore <- named_map(c("none","prevent","remove","supply"),function(ch){
  input$x_change <- ch
  outputs(c("x_change_hint","x_change_explanation","x_table_note"))
})
save_data(list(common=common,initial=initial,comparison=comparison,trials=trials,pear=pear,
  carry=carry,revisions=revisions,training=training,rules=rules,tries=tries,
  design=design_choice,explore=explore),"inquiry.json")
source(file.path(root,"web","finish.R"))
