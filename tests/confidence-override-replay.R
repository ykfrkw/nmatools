find_assignment <- function(x, key) {
  if (!is.call(x) && !is.expression(x)) return(NULL)
  if (is.call(x) && identical(x[[1]], as.name("<-")) &&
      identical(paste(deparse(x[[2]]), collapse = ""), key)) return(x)
  for (i in seq_along(x)) {
    hit <- tryCatch(find_assignment(x[[i]], key), error = function(e) NULL)
    if (!is.null(hit)) return(hit)
  }
  NULL
}
load_binding <- function(parsed, target, env) {
  statement <- find_assignment(parsed, target)
  stopifnot(!is.null(statement))
  eval(statement, envir = env)
}
app <- system.file("app", "modules", package = "nmatools")
B <- parse(file.path(app, "module_B_cinema.R"), encoding = "UTF-8")
D <- parse(file.path(app, "module_D_dashboard.R"), encoding = "UTF-8")
e <- new.env()
e$reactive <- function(expr) {
  body <- substitute(expr); origin <- parent.frame()
  function() eval(body, origin)
}
e$req <- function(...) stopifnot(...)
e$`%||%` <- function(x,y) if (is.null(x)) y else x
e$input <- list()
load_binding(B, "compute_auto_confidence", e)
load_binding(B, "cinema_results", e)
load_binding(D, "cinema_merged", e)
load_binding(D, "nmv_cinema_df", e)
load_binding(D, "build_r_script", e)
fixture <- read.csv(system.file("extdata", "w2i_cinema.csv", package = "nmatools"), check.names=FALSE)
fixture <- fixture[match(c("CBT-I:Pharmacotherapy","CBT-I:Combination"),
                         fixture$Comparison),]
stopifnot(nrow(fixture)==2)
target <- c("CBT-I","Pharmacotherapy")
cols <- c("Within-study bias","Reporting bias","Indirectness","Imprecision","Heterogeneity","Incoherence")
inputs <- setNames(lapply(cols,function(k) fixture[[k]]),paste0("domain",1:6))
ad <- list(comps=data.frame(t1=rep(target[1],2),t2=c(target[2],"Combination")), n_studies=fixture[["Number of studies"]],
           evidence_type=rep("mixed",2), model_type="random",
           net=list(trts=target,sm="OR",reference.group=target[2]))
mat <- matrix(NA_real_,2,2,dimnames=list(target,target))
for (k in c("TE.random","lower.random","upper.random")) ad$net[[k]] <- mat
for(i in 1:6) ad[[paste0("d",i)]] <- inputs[i]
e$auto_domains <- function() ad
e$cinema_data <- function() e$cinema_results()
# Simulate the Shiny input boundary, executing the original handler bodies.
e$ui_events <- new.env()
e$observeEvent <- function(eventExpr, handlerExpr) {
  key <- paste(deparse(substitute(eventExpr)), collapse = "")
  body <- substitute(handlerExpr); origin <- parent.frame()
  e$ui_events[[key]] <- function() eval(body, origin)
}
find_observer <- function(x, key) {
  if (!is.call(x) && !is.expression(x)) return(NULL)
  if (is.call(x) && identical(x[[1]], as.name("observeEvent")) &&
      identical(paste(deparse(x[[2]]), collapse=""), key)) return(x)
  for (i in seq_along(x)) {
    hit <- tryCatch(find_observer(x[[i]], key),error=function(e) NULL)
    if(!is.null(hit)) return(hit)
  }
  NULL
}
rv <- function(x) { force(x); function(new) { if(missing(new)) x else {x <<- new; invisible(new)} } }
e$run_counter <- rv(0)
e$confidence_store <- rv(list(run=0,records=list()))
e$active_confidence_edit <- rv(NULL)
e$session <- list()
e$ns <- identity
for(n in c("modalDialog","p","strong","selectInput","textAreaInput","tagList","modalButton","actionButton"))
  e[[n]] <- function(...) list(...)
e$showModal <- function(...,session=NULL) invisible(NULL)
e$removeModal <- function(...,session=NULL) invisible(NULL)
notes <- NULL
e$showNotification <- function(message,...) { notes <<- message }
e$summary_df <- function() data.frame(Comparison=e$cinema_merged()$comparison)
load_binding(B,"CONFIDENCE_CHOICES",e)
load_binding(B,"normalize_confidence_override",e)
load_binding(B,"confidence_records",e)
load_binding(B,"edit_confidence",e)
e$cinema_module <- list(edit_confidence=e$edit_confidence)
for (k in c("input$confidence_edit_row","input$save_confidence")) eval(find_observer(B,k),e)
eval(find_observer(D,"input$conf_edit"),e)
base <- e$nmv_cinema_df()
stopifnot(base[["Confidence rating"]][1]=="Moderate")
# CINeMA panel.
e$input <- list(confidence_edit_row=1,edit_rating="Low",edit_reason="  test rationale A  ")
e$ui_events[["input$confidence_edit_row"]]()
e$ui_events[["input$save_confidence"]]()
a <- e$nmv_cinema_df()
stopifnot(a[["Confidence rating"]][1]=="Low", a[["Reason(s) for downgrading"]][1]=="test rationale A", identical(a[2,],base[2,]))
# Report panel opens the same editor, with the same saved values, and can modify them.
e$input <- list(conf_edit=1,edit_rating="Very low",edit_reason="test rationale B")
e$ui_events[["input$conf_edit"]]()
stopifnot(e$active_confidence_edit()$comparison=="CBT-I vs Pharmacotherapy")
e$ui_events[["input$save_confidence"]]()
z <- e$nmv_cinema_df()
stopifnot(z[["Confidence rating"]][1]=="Very low", z[["Reason(s) for downgrading"]][1]=="test rationale B", identical(z[2,],base[2,]))
csv <- tempfile(fileext=".csv")
write.csv(z,csv,row.names=FALSE)
stopifnot(identical(z,read.csv(csv,check.names=FALSE)))
# Missing reason must not replace saved record.
e$input <- list(conf_edit=1,edit_rating="High",edit_reason="  ")
e$ui_events[["input$conf_edit"]]()
e$ui_events[["input$save_confidence"]]()
stopifnot(identical(e$nmv_cinema_df(),z),grepl("Enter a reason",notes))
# An edit opened for an old analysis cannot be applied to the next run.
e$run_counter(1)
e$input <- list(edit_rating="Low",edit_reason="stale")
e$ui_events[["input$save_confidence"]]()
stopifnot(identical(e$nmv_cinema_df(),base),grepl("analysis changed",notes))
# Clearing manual confidence also clears its reason.
e$input <- list(conf_edit=1,edit_rating="Low",edit_reason="test new run")
e$ui_events[["input$conf_edit"]]()
e$ui_events[["input$save_confidence"]]()
e$input <- list(conf_edit=1,edit_rating="",edit_reason="not retained")
e$ui_events[["input$conf_edit"]]()
e$ui_events[["input$save_confidence"]]()
stopifnot(identical(e$nmv_cinema_df(),base))
# Execute the generated snapshot restore, without re-running statistical plots.
script <- e$build_r_script(ad$net,target[2],"OR",csv)
restore <- grep("^ratings_file|^if \\(file.exists|^  |^}", strsplit(script,"\n")[[1]], value=TRUE)
snapshot <- new.env()
invisible(capture.output(eval(parse(text=restore),snapshot)))
stopifnot(identical(snapshot$cinema_ratings,z))
unlink(csv)
cat("PASS: attached trial fixture one comparison; both actual module handlers save rating + reason; CSV preserves both; blank reason rejected; stale edit rejected; reset restores suggestion.
")
