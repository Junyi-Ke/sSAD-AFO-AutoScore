# Keep the two scripts together and run these commands from the repository root.
# Use the supplied synthetic data. Keep outputs outside this repository.
# Rscript --vanilla analysis.R --demo example ../demo_results
# Rscript --vanilla sensitivity.R --demo example ../demo_results - example/sources.csv
#
# To generate a fresh set of synthetic inputs, specify a new or empty directory.
# Rscript --vanilla analysis.R --example ../new_example
# Each generated sources.csv belongs to the 06 workbook in the same directory.
# The demo reduces the model search and resampling schedules. It illustrates the
# workflow. Reproducing study estimates requires authorized data.
#
# Full run on an approved local system with private inputs and outputs.
# Rscript --vanilla analysis.R ../study/input ../study/output ../study/flow.csv
# Rscript --vanilla sensitivity.R ../study/input ../study/output ../study/flow.csv ../study/sources.csv
# Use separate, access-controlled directories for all study data, assignments,
# screening counts, logs, predictions, and intermediate states. Never substitute
# study files for the synthetic files in example/.
# Use 06. for eligible additional events and 07. for dated outpatient tests.
# Verify identities, spirometry quality, visit sequences, and recruitment sites
# against the source records before running the analysis. The post hoc comparison
# conditions on these inputs and cannot correct for selection bias at extraction.
sensitivity_path <- local({
  f<-Filter(Negate(is.null),lapply(sys.frames(),function(x)x$ofile))
  if(length(f)) tail(f,1)[[1]] else sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
})
source(file.path(dirname(normalizePath(sensitivity_path)),"analysis.R"),local=TRUE,encoding="UTF-8")

frozen_summary <- function(y,p,label,cfg,seed){
  stopifnot(!anyNA(y),!anyNA(p),all(is.finite(p)),length(y)==length(p),all(y%in%0:1))
  stat<-function(i) c(AUC=auc_rank(y[i],p[i]),Brier=mean((y[i]-p[i])^2),
                        calibration_stats(y[i],p[i]))
  set_seed(seed)
  est<-stat(seq_along(y))
  bs<-replicate(cfg$bootstrap,stat(sample.int(length(y),length(y),TRUE)))
  ci<-t(apply(bs,1,bootstrap_bounds,cfg=cfg))
  data.frame(sample=label,n=length(y),events=sum(y),event_rate=mean(y),
             metric=names(est),estimate=unname(est),ci,row.names=NULL)
}
baseline_summary <- function(x,label){
  x$BMI<-x$weight/(x$height/100)^2
  use<-c("age","BMI","FEV1_FVC","FEV1_pp","MEF50_pp","MEF75_pp","PEF_pp","MMEF_pp","MEF25_pp")
  z<-bind_rows(lapply(use,function(v)
    cbind(data.frame(sample=label,variable=v),as.data.frame(as.list(as12_numeric_summary(x[[v]]))))))
  for(v in c("gender","smoking","PRISm")){
    for(k in if(v=="smoking")0:2 else 0:1){
      a<-x[[v]]
      z<-bind_rows(list(z,data.frame(sample=label,variable=paste(v,k,sep="_"),n=nrow(x),
        nonmissing=sum(!is.na(a)),missing=sum(is.na(a)),count=if(all(is.na(a)))NA_real_ else sum(a==k,na.rm=TRUE),proportion=if(all(is.na(a)))NA_real_ else mean(a==k,na.rm=TRUE))))
    }
  }
  z
}
read_sheet<-function(path,n)as.data.frame(readxl::read_excel(path,sheet=n,col_types="text",.name_repair="minimal"))
hospital_restriction <- function(cfg,input,fit){
  groups <- input$hospital_history
  assert(identical(input$cohorts$hospital$key,groups$without_record$key),
         "Primary outpatient stratum has changed")
  bind_rows(lapply(seq_along(groups),function(i){
    z<-predict_model_set(fit,groups[[i]])
    z<-z[z$model=="AS",]
    frozen_summary(z$y,z$probability,names(groups)[i],cfg,cfg$seed+210000L+i)
  }))
}

# Only the original outpatient cohort and its subsets are described here.
# This file cannot recover the separate reasons for upstream screening exclusions.
outpatient_visits <- function(cfg,input){
  paths <- list.files(cfg$data_dir,pattern="^07\\..*\\.xlsx$",full.names=TRUE)
  if(!length(paths)){
    message("No 07. workbook found. Skipping outpatient visit counts.")
    return(NULL)
  }
  assert(length(paths)==1,"Provide one dated outpatient history workbook (07.)")
  fields <- names(readxl::read_excel(paths[1],n_max=0,.name_repair="minimal"))
  need <- c("ID","test_time","FEV1/FVC","MEF50.pp","MEF75.pp")
  assert(!anyDuplicated(fields)&&all(need%in%fields),"Unexpected dated visit schema")
  tp <- rep("skip",length(fields))
  tp[match(need,fields)] <- c("text","date","numeric","numeric","numeric")
  w <- as.data.frame(readxl::read_excel(paths[1],col_types=tp,.name_repair="minimal"))
  w$ID <- trimws(w$ID)
  a <- input$hospital_history$full
  w <- w[w$ID %in% a$id,,drop=FALSE]
  assert(setequal(w$ID,a$id)&&!anyNA(w$test_time)&&!anyNA(w[["FEV1/FVC"]]),
         "Check the outpatient identifiers, dates and ratios")
  w$day <- as.Date(w$test_time,tz="UTC")
  w <- w[order(w$ID,w$day),]
  assert(!anyDuplicated(w[c("ID","day")]),"Resolve multiple tests on the same date before counting visits")
  b <- w[match(a$id,w$ID),,drop=FALSE]
  for(n in c("FEV1/FVC","MEF50.pp","MEF75.pp")){
    v <- a[[unname(as12_primary_fields()[n])]]
    assert(length(v)==nrow(a)&&all(abs(v-b[[n]])<1e-6),"Visit and baseline records differ")
  }
  indexes <- split(seq_len(nrow(w)),w$ID)
  z <- do.call(rbind,lapply(a$id,function(id){
    ix <- indexes[[id]]
    assert(length(ix)>=2L,"No follow-up test for an outpatient")
    ratio <- w[["FEV1/FVC"]][ix[-1L]]
    low <- which(ratio<0.70)
    recovery <- length(low)>0L && any(which(ratio>=0.70)>low[1])
    data.frame(tests=length(ix),elapsed=as.integer(diff(range(w$day[ix]))),
               low=length(low)>0L,recovery=recovery)
  }))
  bind_rows(lapply(names(input$hospital_history),function(k){
    j <- match(input$hospital_history[[k]]$id,a$id)
    u <- z[j,]
    data.frame(group=k,n=nrow(u),two_tests=sum(u$tests==2L),
      two_test_percent=100*mean(u$tests==2L),three_or_more=sum(u$tests>=3L),
      three_tests=sum(u$tests==3L),four_tests=sum(u$tests==4L),five_plus=sum(u$tests>=5L),
      min_elapsed_days=min(u$elapsed),low_then_recovery_observed=sum(u$recovery),
      any_low_vs_supplied_disagreements=sum(u$low!=a$y[j]))
  }))
}

# Apply the original score to all outpatients, including those with a recorded
# pulmonary condition or relevant surgery. Fit both updates within this sample.
unrestricted_hospital <- function(cfg,input,fit){
  p <- predict_model_set(fit,input$hospital_history$full,cohort="hospital")
  locked <- p[p$model=="AS",]
  updates <- crossfit_hospital_updates(locked,cfg,cfg$seed+92000L)$predictions
  keep <- c("AS_intercept_crossfit","AS_intercept_slope_crossfit")
  allmods <- unique(updates$model)
  scores <- bind_rows(lapply(keep,function(m)
    evaluate_predictions(updates[updates$model==m,],cfg,cfg$seed+93000L+match(m,allmods),
      "Full outpatient cohort, held-out updates")))
  pairs <- paired_comparisons(updates[updates$model%in%c(keep,"AS_locked"),],
     cfg,cfg$seed+94001L,pairs=lapply(keep,function(m)c(m,"AS_locked")),
     scope="Full outpatient cohort, held-out updates")
  scope <- "Full outpatient sensitivity sample"
  list(predictions=updates,tables=list(
    full_performance=evaluate_predictions(p,cfg,cfg$seed+90001L,scope),
    full_comparisons=paired_comparisons(p,cfg,cfg$seed+90003L,scope=scope),
    full_updates=scores,full_update_comparisons=pairs))
}


read_cases <- function(f,i) {
  raw <- read_sheet(f,i)
  map <- as12_primary_fields()
  cols <- setdiff(names(map),c("ID","time"))
  assert(!anyDuplicated(names(raw)) && all(cols%in%names(raw)),"Invalid baseline fields for the eligible participants")
  a <- raw[cols]
  names(a) <- unname(map[cols])
  for(k in names(a)) {
    u <- as12_numeric(a[[k]])
    assert(!any(u$invalid),paste("Invalid input",k))
    a[[k]] <- u$value
  }
  if(all(a$FEV1_FVC>=50 & a$FEV1_FVC<=100))a$FEV1_FVC <- a$FEV1_FVC/100
  if(all(a$height>0.5 & a$height<3,na.rm=TRUE))a$height <- a$height*100
  assert(all(a$y==1 & a$age>=18 & a$FEV1_FVC>=.70 & a$FEV1_FVC<=1) &&
      all(rowSums(a[c("MMEF_pp","MEF50_pp","MEF25_pp")]<65,na.rm=TRUE)>=2) &&
      all(is.finite(a$MEF50_pp)&is.finite(a$MEF75_pp)),"Check case eligibility, endpoint or units")
  a$sheet <- i
  a$sheet_row <- seq_len(nrow(a))+1L
  a
}

# Only the originally fitted score is evaluated before and after the additions.
score_rows <- function(d,fit,key,y) {
  sm <- fit$score_model
  stopifnot(all(complete.cases(d[sm$variables])),!anyDuplicated(key))
  s <- score_values(sm,d,"percent")
  data.frame(key=key,y=as.integer(y),score=s,AS=score_fitted_value(sm,s,"percent"))
}

# Resample the reference records once for both samples. Added records
# form a separate stratum. Multinomial draws over unique (score, label) cells
# are an exact compression of draws of individual subjects with replacement.
change_ci <- function(ref,cur,B,seed) {
  n <- nrow(ref)
  stopifnot(nrow(cur)>=n,identical(ref$key,cur$key[seq_len(n)]),
            all(ref$score==cur$score[seq_len(n)]),identical(ref$y,cur$y[seq_len(n)]),
            !anyDuplicated(cur$key))
  set_seed(seed)
  compress <- function(x) {
    tab <- aggregate(rep(1L,nrow(x)),x,sum)
    list(freq=rmultinom(B,nrow(x),tab$x),g=tab)
  }
  a <- compress(data.frame(score=ref$score,event=ref$y))
  more <- nrow(cur)-n
  values <- sort(unique(cur$score))
  if(more>0) {
    ind <- n+seq_len(more)
    b <- compress(data.frame(score=cur$score[ind],new=cur$y[ind]))
  }
  by_score <- function(x,w) {
    counts <- rowsum(w,match(x,values),reorder=TRUE)
    out <- matrix(0,length(values),B)
    out[as.integer(rownames(counts)),] <- counts
    out
  }
  tally <- function(g,k) by_score(g$g$score,g$freq*g$g[[k]])
  tot <- by_score(a$g$score,a$freq)
  u <- tally(a,"event")
  v <- u
  auc <- function(pos,neg) {
    wins <- small <- rep(0,B)
    for(j in seq_len(nrow(pos))) {
      wins <- wins+pos[j,]*(small+.5*neg[j,])
      small <- small+neg[j,]
    }
    wins/(colSums(pos)*small)
  }
  old <- auc(u,tot-u)
  if(more>0) {
    v <- v+tally(b,"new")
    tot <- tot+by_score(b$g$score,b$freq)
  }
  d <- auc(v,tot-v)-old
  d <- d[is.finite(d)]
  assert(length(d)>=.95*B,"Insufficient bootstrap draws")
  estimate <- auc_rank(cur$y,cur$score)-auc_rank(ref$y,ref$score)
  c(change=estimate,lower=unname(quantile(d,.025)),upper=unname(quantile(d,.975)),draws=length(d))
}

frozen_case_performance <- function(cur,ref,co,plan,B,seed) {
  y <- cur$y
  stopifnot(!anyDuplicated(cur$key),all(y%in%0:1),length(unique(y))==2)
  roc <- pROC::roc(y,cur$score,levels=0:1,direction="<",quiet=TRUE)
  ci <- as.numeric(pROC::ci.auc(roc,method="delong"))
  a <- auc_rank(y,cur$score)
  stopifnot(abs(a-ci[2])<1e-10)
  st <- data.frame(cohort=co,scenario=plan,n=nrow(cur),events=sum(y),event_rate=mean(y),
        AUC=a,auc_lower=ci[1],auc_upper=ci[3],Brier=mean((y-cur$AS)^2),
        as.list(calibration_stats(y,cur$AS)))
  delta <- if(plan=="original")c(change=0,lower=NA,upper=NA,draws=0) else change_ci(ref,cur,B,seed)
  cbind(st,as.data.frame(as.list(delta)))
}


# Recruitment cohort is verified before scoring. A file address is a join key only.
read_site_cases <- function(data_dir,origin,flow=NULL) {
  f <- input_file(data_dir,"06.")
  if(is.null(origin)) origin <- file.path(data_dir,"sources.csv")
  assert(file.exists(origin),"A verified recruitment-cohort key is required")
  key <- read.csv(origin,check.names=FALSE,stringsAsFactors=FALSE,colClasses="character")
  cols <- c("workbook_sha256","sheet","sheet_row","cohort")
  assert(identical(names(key),cols) && !anyNA(key) && nrow(key)>0 &&
         all(key$workbook_sha256==hash_file(f)),"Check the site key and its workbook checksum")
  levels <- c("development","community")
  assert(all(key$cohort %in% levels) && all(grepl("^[1-9][0-9]*$",key$sheet)) &&
         all(grepl("^[1-9][0-9]*$",key$sheet_row)),"Invalid site assignment or record address")
  pieces <- lapply(seq_along(readxl::excel_sheets(f)),function(i) read_cases(f,i))
  rows <- do.call(rbind,pieces)
  addr <- paste(key$sheet,key$sheet_row,sep="/")
  observed <- paste(rows$sheet,rows$sheet_row,sep="/")
  assert(!anyDuplicated(addr) && !anyDuplicated(observed) &&
         length(addr)==length(observed) && setequal(addr,observed),
         "Each eligible record must have exactly one recruitment cohort")
  assignment <- key$cohort[match(observed,addr)]
  rows$record_key <- paste0("added_",seq_len(nrow(rows)))
  rows$sheet <- rows$sheet_row <- NULL
  groups <- split(rows,factor(assignment,levels=levels))
  n <- vapply(groups,nrow,integer(1))
  assert(all(n>0) && sum(n)==nrow(rows),"Check the eligible records for both cohorts")
  if(!is.null(flow)) {
    qc <- quality_review(read.csv(flow,check.names=FALSE))
    if(!is.null(qc))
      assert(all(n==c(qc$site_development,qc$site_community)),
             "Verified cohort totals do not agree with the screening file")
  }
  groups
}

# Describe the workload implied by the historical analysis. No operational
# cut-off or individual flags are exported. Only development outcomes select
# the old operating point. Hospital updates use held-out values.
historical_burden <- function(cfg,data,search,external,updates,full=NULL) {
  rows <- list()
  sel <- search$selected
  for(r in seq_len(cfg$inner_repeats)){
    ff <- stratified_folds(data$y,cfg$inner_folds,search$seed+r*10000L)
    for(f in seq_len(cfg$inner_folds)){
      tr <- data[ff!=f,,drop=FALSE]
      va <- data[ff==f,,drop=FALSE]
      seed <- search$seed+r*10000L+f*100L
      vars <- head(rank_all(tr,cfg,seed)$variable,sel$k)
      fit <- fit_model_set(tr,vars,sel,cfg,seed+10L+match(sel$balance,cfg$balance_methods))
      p <- predict_model_set(fit,va)
      p <- p[p$model=="AS",]
      p$repeat_id <- r
      rows[[length(rows)+1L]] <- p
    }
  }
  z <- bind_rows(rows)
  assert(nrow(z)==nrow(data)*cfg$inner_repeats &&
         !anyDuplicated(paste(z$key,z$repeat_id)),"Incomplete development predictions")
  u <- sort(unique(z$probability))
  a <- vapply(u,function(t)mean(z$probability[z$y==1]>=t),numeric(1))
  b <- vapply(u,function(t)mean(z$probability[z$y==0]<t),numeric(1))
  j <- a+b-1
  ties <- which(abs(j-max(j))<1e-12)
  historical <- u[ties[order(-a[ties],u[ties])][1]]
  count <- function(p,m,where){
    p <- p[p$model==m,]
    assert(nrow(p)>0 && !anyDuplicated(p$key) && all(is.finite(p$probability)),
           "Expected one evaluable fitted value per participant")
    y <- p$y
    flag <- p$probability>=historical
    data.frame(sample=where,model=m,n=nrow(p),events=sum(y),flagged=sum(flag),
      detected=sum(flag & y==1),false_positive=sum(flag & y==0),missed=sum(!flag & y==1),
      true_negative=sum(!flag & y==0),sensitivity=mean(flag[y==1]),
      specificity=mean(!flag[y==0]),positive_predictive_value=mean(y[flag]))
  }
  orig <- list(count(external,"AS","community"),
    count(updates,"AS_intercept_crossfit","hospital"),
    count(updates,"AS_intercept_slope_crossfit","hospital"))
  if(!is.null(full))orig <- c(orig,list(
    count(full,"AS_intercept_crossfit","hospital_full"),
    count(full,"AS_intercept_slope_crossfit","hospital_full")))
  bind_rows(orig)
}

evaluate_site_additions <- function(cfg,input,fit,groups_by_site) {
  co <- c("development","community")
  all_added <- do.call(rbind,unname(groups_by_site[co]))
  assert(!anyDuplicated(all_added$record_key),"Duplicate record key")
  baseline <- list(all_added=baseline_summary(all_added,"all_added"))
  counts <- est <- list()
  B <- if(cfg$profile=="test")200L else 20000L
  for(i in seq_along(co)) {
    label <- co[i]
    d <- input$cohorts[[label]]
    add <- groups_by_site[[label]]
    stopifnot(nrow(add)>0L,all(add$y==1))
    baseline[[label]] <- baseline_summary(add,paste0(label,"_added"))
    ref <- score_rows(apply_preprocessor(d,fit$preprocess),fit,paste0("ref_",d$id),d$y)
    new_scores <- score_rows(add,fit,add$record_key,add$y)
    combined <- rbind(ref,new_scores)
    stopifnot(identical(ref,combined[seq_len(nrow(ref)),,drop=FALSE]),
              sum(combined$y)==sum(ref$y)+nrow(add),nrow(combined)==nrow(d)+nrow(add))
    counts[[label]] <- data.frame(cohort=label,original_n=nrow(d),
      original_events=sum(d$y),added_n=nrow(add),added_events=sum(add$y),
      expanded_n=nrow(combined),expanded_events=sum(combined$y))
    groups <- list(original=ref,appended=combined)
    for(nm in names(groups)) {
      v <- frozen_case_performance(groups[[nm]],ref,label,nm,B,cfg$seed+250000L+100L*i+match(nm,names(groups)))
      est[[paste(label,nm)]] <- v
    }
  }
  list(site_counts=bind_rows(counts),site_baseline=bind_rows(baseline),
       site_performance=bind_rows(est))
}

# Select K anew using all successful inner candidates for each outer training set.
# Fixed held-out folds and training seeds are shared with the primary procedure.
# There is no threshold or comparator refit in this rank-only sensitivity analysis.
select_size_nested <- function(cfg,development,outer) {
  cfg$selection_policy<-"auc_tolerance"
  chosen<-preds<-list()
  for(r in seq_len(cfg$outer_repeats))for(f in seq_len(cfg$outer_folds)){
    ids<-outer$fold_assignments
    hold<-ids$key[ids$repeat_id==r & ids$fold==f]
    train<-development[!development$key%in%hold,];valid<-development[development$key%in%hold,]
    s<-outer$search_summary
    grid<-s[s$repeat_id==r & s$outer_fold==f,]
    assert(nrow(grid)==nrow(model_grid(cfg)),"Incomplete inner search summary")
    sel<-select_configuration(grid,cfg)$selected
    seed<-as.integer(cfg$seed+700000L+r*100000L+f*1000L)
    variables<-head(rank_all(train,cfg,seed+1L+990000L)$variable,sel$k)
    prep<-fit_preprocessor(train,cfg)
    sm<-fit_score(apply_preprocessor(train,prep),variables,sel$recipe,sel$balance,cfg,seed+2L)
    d<-apply_preprocessor(valid,prep)
    score<-score_values(sm,d,"percent")
    p<-score_fitted_value(sm,score)
    ix<-length(chosen)+1L
    chosen[[ix]]<-data.frame(repeat_id=r,fold=f,k=sel$k,id=sel$id,recipe=sel$recipe,
                               balance=sel$balance,inner_auc=sel$AUC,best=sel$global_best_auc,
                               variables=paste(variables,collapse=", "),n=nrow(valid),events=sum(valid$y))
    preds[[ix]]<-data.frame(repeat_id=r,fold=f,key=valid$key,y=valid$y,p=p,score=score)
  }
  pp<-bind_rows(preds)
  m<-bind_rows(lapply(seq_len(cfg$outer_repeats),function(r) {
    z<-pp[pp$repeat_id==r,]
    assert(!anyDuplicated(z$key)&&setequal(z$key,development$key),"Invalid OOF coverage")
    frozen_summary(z$y,z$p,paste0("repeat_",r),cfg,cfg$seed+230000L+r)
  }))
  csv_out(pp,cfg,"size_reselection_oof",private=TRUE)
  list(reselected_sizes=bind_rows(chosen),reselected_performance=m)
}

site_screening <- function(flow,counts) {
  qc <- quality_review(read.csv(flow,check.names=FALSE))
  if(is.null(qc))return(NULL)
  n <- counts$added_n[match(c("development","community"),counts$cohort)]
  assert(length(n)==2L && all(n==c(qc$site_development,qc$site_community)),
         "Screening and analysis counts differ")
  data.frame(group=c("excluded_for_fluctuation","failed_quality_review","eligible",
                    "added_to_development","added_to_community"),
             n=c(qc$excluded3,qc$fluctuation_failed_qc,sum(n),n))
}

run_sensitivity<-function(data_dir,output_dir,demo=FALSE,flow=NULL,origin=NULL){
  additions <- read_site_cases(data_dir,origin,flow)
  cfg<-project_config(data_dir,output_dir,demo)
  if(!all(file.exists(vapply(sprintf("%02d",2:10),function(k) state_path(cfg,k),"")))){
    message("Building the primary models before sensitivity analysis.")
    run_analysis(data_dir,output_dir,flow=flow,demo=demo)
  }
  cfg<-set_imputation_mode(cfg)
  input<-read_state(cfg,"02")
  fit<-read_state(cfg,"06")$bundle
  outer<-read_state(cfg,"07")
  run_stage(cfg,"10",step10_main)
  lln<-read_state(cfg,"10")
  sensitivity_results(cfg,input,fit,outer,lln,flow,additions,read_state(cfg,"05"),
    read_state(cfg,"08")$predictions,read_state(cfg,"09")$recalibration_predictions)
}

sensitivity_results<-function(cfg,input,fit,outer,lln,flow,additions,search,external,updates,primary=read_state(cfg,"09")){
  results<-c(list(hospital_restriction=hospital_restriction(cfg,input,fit)),
    evaluate_site_additions(cfg,input,fit,additions),
    select_size_nested(cfg,input$cohorts$development,outer),
    list(lln_agreement=lln$endpoint_agreement,lln_frozen=lln$frozen_performance,
         lln_refit=lln$refit$performance))
  if(!is.null(flow))results$site_screening <- site_screening(flow,results$site_counts)
  more <- unrestricted_hospital(cfg,input,fit)
  results <- c(results,more$tables)
  # Reuse existing intervals when the same fitted score is reported twice.
  by_history <- results$hospital_restriction
  align_intervals <- function(tbl,group,ref){
    ref <- ref[ref$cohort=="hospital" & ref$model=="AS",,drop=FALSE]
    ix <- which(tbl$sample==group & tbl$metric %in% ref$metric)
    pos <- match(tbl$metric[ix],ref$metric)
    assert(length(ix)>0L && all(tbl$n[ix]==ref$n[pos]) &&
           all(abs(tbl$estimate[ix]-ref$estimate[pos])<1e-7),
           "Frozen outpatient results do not agree")
    for(k in c("estimate","lower","upper"))tbl[ix,k] <- ref[pos,k]
    tbl$valid[ix] <- ref$bootstrap_valid[pos]
    tbl
  }
  by_history <- align_intervals(by_history,"without_record",primary$hospital_performance)
  by_history <- align_intervals(by_history,"without_record",primary$calibration_metrics)
  results$hospital_restriction <- align_intervals(by_history,"full",results$full_performance)
  results$hospital_visits <- outpatient_visits(cfg,input)
  results$historical_burden<-historical_burden(cfg,input$cohorts$development,search,external,updates,more$predictions)
  for(nm in names(results))csv_out(results[[nm]],cfg,nm)
  export_workbook(results,file.path(cfg$output_dir,"sensitivity.xlsx"),cfg)
  invisible(results)
}

if(sys.nframe()==0L){
  argv<-commandArgs(TRUE)
  if(length(argv)==2L && argv[1]=="--example"){
    make_example(argv[2]);quit(status=0)
  }
  demo<-length(argv)>0 && argv[1]=="--demo"
  if(demo)argv<-argv[-1]
  if(!length(argv)%in%2:4)stop("Usage: Rscript sensitivity.R [--demo] input_dir output_dir [flow.csv] [sources.csv]")
  run_sensitivity(argv[1],argv[2],demo,if(length(argv)>=3L && argv[3]!="-")argv[3] else NULL,
    if(length(argv)==4L)argv[4] else NULL)
}
