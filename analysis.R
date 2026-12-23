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
# Input workbooks for this script have unique prefixes 01. through 05.
# Optional flow columns are cohort, screened, excluded1 to excluded4, then
# fluctuation_failed_qc, site_development, and site_community as a group.
# Study environment: R 4.5.3, readxl 1.4.5, randomForest 4.7-1.2, brglm2 1.1.0,
# pROC 1.19.0.1, digest 0.6.37, jsonlite 1.9.1, ggplot2 3.5.1, patchwork 1.3.0,
# ragg 1.3.3, openxlsx 4.2.8, missForestPredict 1.0.1, and ranger 0.18.0.
analysis_file <- local({
  fs <- Filter(Negate(is.null),lapply(sys.frames(),function(x)x$ofile))
  f <- if(length(fs)) tail(fs,1)[[1]] else sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])
  if(length(f)&&!is.na(f))normalizePath(f,mustWork=FALSE) else ""
})
AS12_VERSION <- "2.0"
.as12_preprocess_cache <- new.env(parent=emptyenv())
assert <- function(ok, message) if(!isTRUE(ok)) stop(message, call.=FALSE)
set_seed <- function(seed) {
  RNGkind("Mersenne-Twister","Inversion","Rejection")
  set.seed(as.integer(as.double(seed) %% 2147483646))
}
default_config <- function(root=getwd()) {
  list(version=AS12_VERSION, root=root, data_dir=file.path(root,"data"),
    output_dir=file.path(root,"results"), profile="study", seed=20261008L,
    install_missing=FALSE, rf_trees=1000L, ranking_bootstrap=100L,
    rf_impute_trees=300L, rf_impute_maxiter=5L, rf_impute_threads=1L,
    rf_impute_selftest=FALSE,
    # Broad plausibility bounds for input checks. These are not reference intervals.
    plausibility_bounds=list(age=c(0,125), height=c(80,250), weight=c(15,350),
      BMI=c(7,100), FEV1_FVC=c(0,1), percent_predicted=c(0,300)),
    inner_folds=5L, inner_repeats=3L, outer_folds=5L, outer_repeats=2L,
    bootstrap=1000L, calibration_folds=5L, calibration_repeats=1L,
    candidates=c("age","gender","BMI","smoking","FEV1_FVC","FEV1_pp","PEF_pp",
                 "MEF75_pp","MMEF_pp","MEF50_pp","MEF25_pp"),
    categorical=c("gender","smoking"), candidate_k=1:11,
    recipes=c("quantile","quartile","rounded"),
    balance_methods=c("None","ROS","SMOTE","ADASYN","SMOTE_Tomek"),
    selection_policy="fixed_k", fixed_k=3L,
    auc_tolerance=.005,
    min_bin_n=20L, min_bin_events=1L, synthetic_k=5L,
    min_ci_fraction=.95, lln_refit=TRUE, lln_nested=FALSE,
    plot_dpi=300L, input_files=c(development="02.",community="03.",hospital="01.",lln="04.",history="05."))
}
required_packages <- function() c("readxl","randomForest","brglm2","pROC","digest","jsonlite",
   "ggplot2","patchwork","ragg","openxlsx","missForestPredict","ranger")
ensure_packages <- function(cfg) {
  missing <- required_packages()[!vapply(required_packages(),requireNamespace,logical(1),quietly=TRUE)]
  assert(!length(missing),paste("Install required R packages:",paste(missing,collapse=", ")))
  assert(utils::packageVersion("missForestPredict") >= "1.0.1",
    "missForestPredict >= 1.0.1 is required; update the package")
}
runtime_versions <- function() list(R=as.character(getRversion()),
  packages=setNames(vapply(required_packages(),function(p)as.character(packageVersion(p)),character(1)),required_packages()))
hash_object <- function(x) digest::digest(x,algo="sha256")
hash_file <- function(path) digest::digest(file=path,algo="sha256")
bind_rows <- function(xs) {
  xs <- Filter(function(x)is.data.frame(x)&&nrow(x)>0L,xs)
  if(!length(xs)) return(data.frame())
  cols <- unique(unlist(lapply(xs,names),use.names=FALSE))
  out <- do.call(rbind,lapply(xs,function(x){for(n in setdiff(cols,names(x)))x[[n]]<-NA;x[cols]}))
  rownames(out)<-NULL;out
}
atomic_rds <- function(x,path) {
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  tmp <- tempfile(pattern=".write_",tmpdir=dirname(path));saveRDS(x,tmp,version=3)
  backup <- paste0(path,".previous")
  if(file.exists(backup)) unlink(backup)
  if(file.exists(path)) assert(file.rename(path,backup),paste("Cannot back up",path))
  ok <- file.rename(tmp,path)
  if(!ok && file.exists(backup)) file.rename(backup,path)
  assert(ok,paste("Cannot save",path));if(file.exists(backup))unlink(backup)
  invisible(path)
}
csv_out <- function(x,cfg,name,private=FALSE) {
  dest<-file.path(cfg$output_dir,if(private)"private" else "tables",paste0(name,".csv"))
  dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE)
  utils::write.csv(x,dest,row.names=FALSE,na="",fileEncoding="UTF-8");invisible(dest)
}
state_path <- function(cfg,step) file.path(cfg$output_dir,"states",paste0("step",step,".rds"))
checkpoint_path <- function(cfg,label) file.path(cfg$output_dir,"checkpoints",paste0(gsub("[^a-zA-Z0-9_-]","_",label),".rds"))
checkpoint_get <- function(cfg,label,key) {
  p<-checkpoint_path(cfg,label);if(!file.exists(p))return(NULL)
  z<-tryCatch(readRDS(p),error=function(e)NULL)
  if(!is.null(z)&&identical(z$key,key))z$value else NULL
}
checkpoint_put <- function(value,cfg,label,key) atomic_rds(list(key=key,value=value),checkpoint_path(cfg,label))
input_file <- function(folder,prefix) {
  f<-list.files(folder,full.names=TRUE)
  f<-f[startsWith(basename(f),prefix)&grepl("[.]xlsx$",f,ignore.case=TRUE)]
  assert(length(f)==1L,paste("Expected one workbook beginning",prefix,"in the input directory"))
  normalizePath(f)
}
project_config <- function(data_dir,output_dir,demo=FALSE) {
  stopifnot(dir.exists(data_dir))
  dir.create(output_dir,showWarnings=FALSE,recursive=TRUE)
  cfg<-default_config(normalizePath(data_dir))
  cfg$data_dir<-cfg$root
  cfg$output_dir<-normalizePath(output_dir)
  assert(cfg$root!=cfg$output_dir,"Use a separate output directory")
  ensure_packages(cfg)
  cfg$input_paths<-setNames(vapply(cfg$input_files,function(p)input_file(cfg$data_dir,p),""),names(cfg$input_files))
  if(demo){
    cfg$profile<-"test";cfg$bootstrap<-20L;cfg$rf_trees<-20L;cfg$ranking_bootstrap<-3L
    cfg$inner_folds<-2L;cfg$inner_repeats<-1L;cfg$outer_folds<-2L
    cfg$recipes<-c("quantile","rounded");cfg$balance_methods<-c("None","ROS")
    cfg$min_bin_n<-6L;cfg$rf_impute_trees<-25L
  }
  cfg$runtime<-runtime_versions()
  cfg$input_hash<-unname(vapply(cfg$input_paths,hash_file,""))
  cfg$signature<-hash_object(list(cfg$input_hash,cfg$runtime,cfg$profile,hash_file(analysis_file)))
  for(s in c("states","logs","tables","private","figures","checkpoints"))
    dir.create(file.path(cfg$output_dir,s),recursive=TRUE,showWarnings=FALSE)
  cfg
}
read_state <- function(cfg,step) {
  z<-readRDS(state_path(cfg,step))
  assert(identical(z$signature,cfg$signature),"Analysis or inputs changed. Re-run analysis.R.")
  z$value
}
run_stage <- function(cfg,i,fun) {
  path<-state_path(cfg,i)
  if(file.exists(path)&&as.integer(i)<11L) {
    z<-tryCatch(readRDS(path),error=function(e)NULL)
    if(identical(z$signature,cfg$signature)){message("Resuming after stage ",i);return(invisible(NULL))}
    rm(z)
  }
  message("Stage ",i)
  z<-fun(cfg)
  atomic_rds(list(signature=cfg$signature,value=z),path)
  invisible(NULL)
}
stratified_folds <- function(y,k,seed) {
  assert(all(y%in%0:1)&&length(unique(y))==2L&&min(table(y))>=k,"Insufficient class counts for requested folds")
  set_seed(seed);out<-integer(length(y))
  for(cl in 0:1){ii<-which(y==cl);out[ii]<-sample(rep(seq_len(k),length.out=length(ii)))}
  out
}
clip_probability <- function(p) pmin(pmax(p,1e-10),1-1e-10)
capture_fit <- function(expr) {
  ws<-character();ans<-tryCatch(withCallingHandlers(expr,warning=function(w){ws<<-c(ws,conditionMessage(w));invokeRestart("muffleWarning")}),error=function(e)e)
  list(value=ans,warnings=unique(ws),error=inherits(ans,"error"))
}
fit_logit <- function(formula,data,offset=NULL) {
  mf<-model.frame(formula,data=data,na.action=na.fail,drop.unused.levels=FALSE)
  tt<-attr(mf,"terms");X<-model.matrix(tt,mf);y<-model.response(mf)
  if(is.factor(y))y<-as.integer(as.character(y))
  assert(all(y%in%0:1)&&length(unique(y))==2L,"Logistic fit requires both outcome classes")
  assert(all(is.finite(X)),"Nonfinite logistic design")
  off<-if(is.null(offset))rep(0,length(y)) else as.numeric(offset)
  assert(length(off)==length(y)&&all(is.finite(off)),"Invalid logistic offset")
  q<-qr(X,tol=1e-9);keep<-sort(q$pivot[seq_len(q$rank)]);xx<-X[,keep,drop=FALSE]
  aliases<-setdiff(colnames(X),colnames(xx))
  first<-capture_fit(glm.fit(xx,y,family=binomial(),offset=off,control=glm.control(maxit=100,epsilon=1e-8)))
  bad<-first$error||length(first$warnings)>0L
  if(!bad)bad<-!isTRUE(first$value$converged)||any(!is.finite(first$value$coefficients))||
    any(abs(first$value$coefficients)>25)||any(first$value$fitted.values<1e-9|first$value$fitted.values>1-1e-9)
  method<-"MLE";resolved<-first$warnings
  if(first$error)resolved<-c(resolved,conditionMessage(first$value))
  if(bad) {
    method<-"mean_bias_reduced"
    second<-capture_fit(brglm2::brglmFit(xx,y,family=binomial(),offset=off,
      control=brglm2::brglmControl(type="AS_mean",maxit=200,epsilon=1e-8)))
    assert(!second$error,paste("Bias-reduced logistic fit failed:",if(second$error)conditionMessage(second$value)else""))
    f<-second$value;resolved<-c(resolved,second$warnings)
  } else f<-first$value
  assert(isTRUE(f$converged)&&all(is.finite(f$coefficients)),"Logistic fit did not converge to finite coefficients")
  co<-setNames(rep(0,ncol(X)),colnames(X));co[keep]<-f$coefficients
  ww<-pmax(f$fitted.values*(1-f$fitted.values),1e-12)
  vc<-tryCatch(solve(crossprod(xx,xx*ww)),error=function(e)matrix(NA_real_,ncol(xx),ncol(xx)))
  fullvc<-matrix(0,ncol(X),ncol(X),dimnames=list(colnames(X),colnames(X)));fullvc[keep,keep]<-vc
  list(coefficients=co,terms=delete.response(tt),xlevels=stats::.getXlevels(tt,mf),
    contrasts=attr(X,"contrasts"),kept_columns=colnames(xx),vcov=fullvc,method=method,
    diagnostic=paste(c(if(length(aliases))paste0("Explicit zero aliases: ",paste(aliases,collapse=",")),
      if(bad)"MLE instability resolved using mean bias reduction",resolved),collapse="; "))
}
predict_logit <- function(fit,newdata,offset=NULL,type="response") {
  mm<-model.frame(fit$terms,newdata,na.action=na.fail,xlev=fit$xlevels)
  X<-model.matrix(fit$terms,mm,contrasts.arg=fit$contrasts)
  assert(setequal(colnames(X),names(fit$coefficients)),"New logistic design differs from fitted design")
  lp<-as.numeric(X[,names(fit$coefficients),drop=FALSE]%*%fit$coefficients)
  if(!is.null(offset)){assert(length(offset)==length(lp),"Prediction offset length mismatch");lp<-lp+offset}
  assert(all(is.finite(lp)),"Nonfinite logistic prediction")
  if(type=="link")lp else plogis(lp)
}
auc_rank <- function(y,p) {
  assert(length(y)==length(p)&&all(y%in%0:1)&&all(is.finite(p)),"Invalid AUC inputs")
  n1<-sum(y==1);n0<-sum(y==0);if(!n1||!n0)return(NA_real_)
  (sum(rank(p,ties.method="average")[y==1])-n1*(n1+1)/2)/(n1*n0)
}
pr_auc <- function(y,p) {
  if(!sum(y==1))return(NA_real_)
  ord<-order(p,decreasing=TRUE);yy<-y[ord];pp<-p[ord]
  ends<-c(which(diff(pp)!=0),length(pp));tp<-cumsum(yy)[ends]
  sum(diff(c(0,tp/sum(yy)))*tp/ends)
}
# The user-facing output is the sum of points. Fitted values are retained
# internally for the binary-endpoint diagnostics and configuration selection.
metric_vector <- function(y,p) {
  assert(length(y)==length(p)&&all(y%in%0:1)&&all(is.finite(p)&p>=0&p<=1),"Invalid metric inputs")
  auc<-auc_rank(y,p)
  c(AUC=auc,C_index=auc,Brier=mean((y-p)^2),PRAUC=pr_auc(y,p))
}
calibration_stats <- function(y,p) {
  lp<-qlogis(clip_probability(p));d<-data.frame(y=y,lp=lp)
  if(length(unique(y))<2L)return(c(intercept=NA_real_,slope=NA_real_,O_E=sum(y)/sum(p)))
  a<-tryCatch(fit_logit(y~1,d,offset=lp),error=function(e)NULL)
  b<-if(length(unique(lp))>1L)tryCatch(fit_logit(y~lp,d),error=function(e)NULL)else NULL
  c(intercept=if(is.null(a))NA_real_ else unname(a$coefficients[1]),
    slope=if(is.null(b))NA_real_ else unname(b$coefficients["lp"]),O_E=sum(y)/sum(p))
}
bootstrap_bounds <- function(x,cfg) {
  valid<-sum(is.finite(x));ok<-valid>=ceiling(cfg$bootstrap*cfg$min_ci_fraction)
  c(lower=if(ok)unname(quantile(x[is.finite(x)],.025))else NA_real_,
    upper=if(ok)unname(quantile(x[is.finite(x)],.975))else NA_real_,valid=valid)
}
evaluate_predictions <- function(pred,cfg,seed,scope="") {
  assert(all(c("key","cohort","model","y","probability")%in%names(pred)),"Incomplete prediction table")
  groups<-split(pred,interaction(pred$cohort,pred$model,drop=TRUE,lex.order=TRUE));rows<-list()
  for(i in seq_along(groups)) {
    d<-groups[[i]];d<-d[order(d$key),,drop=FALSE];assert(!anyDuplicated(d$key),"Repeated subjects must not be pooled for bootstrap inference")
    point<-metric_vector(d$y,d$probability);set_seed(seed+match(d$cohort[1],sort(unique(pred$cohort))))
    boots<-replicate(cfg$bootstrap,{ix<-sample.int(nrow(d),nrow(d),TRUE);metric_vector(d$y[ix],d$probability[ix])})
    for(m in names(point)){ci<-bootstrap_bounds(boots[m,],cfg);rows[[length(rows)+1L]]<-data.frame(
      cohort=d$cohort[1],model=d$model[1],metric=m,estimate=unname(point[m]),lower=ci["lower"],upper=ci["upper"],
      n=nrow(d),events=sum(d$y),bootstrap_requested=cfg$bootstrap,bootstrap_valid=as.integer(ci["valid"]),scope=scope,row.names=NULL)}
  }
  bind_rows(rows)
}
paired_delong <- function(y,a,b) {
  assert(length(y)==length(a)&&length(a)==length(b),"Unpaired AUC input")
  if(length(unique(y))<2L)return(list(p=NA_real_,method="DeLong unavailable: one outcome class"))
  if(identical(rank(a,ties.method="average"),rank(b,ties.method="average")))
    return(list(p=1,method="Paired DeLong degenerate identity: identical rankings and ties; P defined as 1"))
  ra<-pROC::roc(y,a,levels=0:1,direction="<",quiet=TRUE);rb<-pROC::roc(y,b,levels=0:1,direction="<",quiet=TRUE)
  z<-capture_fit(pROC::roc.test(ra,rb,paired=TRUE,method="delong"))
  assert(!z$error,paste("Paired DeLong failed:",if(z$error)conditionMessage(z$value)else""))
  pv<-as.numeric(z$value$p.value)
  assert(is.finite(pv),"DeLong variance is degenerate with differing rankings; inspect predictions")
  list(p=pv,method=paste(c("Paired DeLong",z$warnings),collapse="; "))
}
paired_comparisons <- function(pred,cfg,seed,pairs=list(c("AS","LR1"),c("AS","LR2")),scope="") {
  rows<-list();counter<-0L
  for(co in unique(pred$cohort)) for(pair in pairs) {
    a<-pred[pred$cohort==co&pred$model==pair[1],];b<-pred[pred$cohort==co&pred$model==pair[2],]
    assert(nrow(a)>0L&&nrow(a)==nrow(b)&&!anyDuplicated(a$key)&&!anyDuplicated(b$key)&&setequal(a$key,b$key),"Model comparisons require exactly paired unique patients")
    b<-b[match(a$key,b$key),];assert(identical(a$key,b$key)&&identical(as.numeric(a$y),as.numeric(b$y)),"Paired comparison outcomes differ")
    delta<-function(ix)metric_vector(a$y[ix],a$probability[ix])-metric_vector(b$y[ix],b$probability[ix])
    point<-delta(seq_len(nrow(a)));counter<-counter+1L;set_seed(seed+counter)
    boots<-replicate(cfg$bootstrap,delta(sample.int(nrow(a),nrow(a),TRUE)))
    de<-paired_delong(a$y,a$probability,b$probability)
    for(m in names(point)) {
      z<-boots[m,];ci<-bootstrap_bounds(z,cfg);good<-is.finite(z)
      pv<-if(ci["valid"]>=ceiling(cfg$bootstrap*cfg$min_ci_fraction))
        (1+sum(abs(z[good]-point[m])>=abs(point[m])))/(sum(good)+1) else NA_real_
      method<-"Paired centered subject bootstrap P; percentile difference CI"
      if(m%in%c("AUC","C_index")){pv<-de$p;method<-paste(de$method,"; paired bootstrap difference CI");if(m=="C_index")method<-paste(method,"; binary C-index equals AUC, not an independent test")}
      rows[[length(rows)+1L]]<-data.frame(cohort=co,comparison=paste(pair,collapse=" - "),model_a=pair[1],model_b=pair[2],metric=m,
        difference=unname(point[m]),lower=ci["lower"],upper=ci["upper"],p_raw=pv,p_holm=NA_real_,method=method,scope=scope,
        bootstrap_requested=cfg$bootstrap,bootstrap_valid=as.integer(ci["valid"]),row.names=NULL)
    }
  }
  out<-bind_rows(rows)
  if(nrow(out))for(co in unique(out$cohort))for(m in unique(out$metric)){
    ix<-which(out$cohort==co&out$metric==m);out$p_holm[ix]<-p.adjust(out$p_raw[ix],method="holm")}
  out
}
score_comparisons <- function(pred,cfg,seed,scope="") paired_comparisons(pred,cfg,seed,
  pairs=list(c("AS","AS_RAW"),c("AS_LINEAR","AS_RAW")),scope=scope)

# 02. Input and quality checks
as12_primary_fields <- function() c(
  ID = "id", PRISm = "PRISm", gender = "gender", Smoking_status = "smoking",
  age = "age", weight = "weight", height = "height", FEV1.pp = "FEV1_pp",
  `FEV1/FVC` = "FEV1_FVC", PEF.pp = "PEF_pp", MEF75.pp = "MEF75_pp",
  MMEF.pp = "MMEF_pp", MEF50.pp = "MEF50_pp", MEF25.pp = "MEF25_pp",
  type = "y", time = "followup_years"
)

as12_lln_fields <- function() c(
  "dataset", "cohort", "id", "gender_raw", "gender_gli", "height_cm",
  "baseline_age", "outcome_time_year", "outcome_age", "gli_ethnicity",
  "baseline_FEV1_FVC", "outcome_FEV1_FVC", "outcome_FEV1_FVC_LLN",
  "fixed_070_AFO", "fixed_070_AFO_recomputed", "GLI_LLN_AFO",
  "baseline_fixed_070_AFO"
)

as12_missing <- function(x) {
  x <- trimws(as.character(x))
  is.na(x) | toupper(x) %in% c("", "NA", "N/A", "NULL", "NAN")
}

as12_numeric <- function(x) {
  blank <- as12_missing(x)
  # Already-numeric values must not round-trip through character formatting:
  # derived BMI can otherwise change in its last binary digits.
  out <- if(is.numeric(x)) as.numeric(x) else suppressWarnings(as.numeric(trimws(as.character(x))))
  out[blank] <- NA_real_
  list(value = out, invalid = !blank & (is.na(out) | !is.finite(out)))
}

as12_empty_flags <- function() data.frame(
  cohort = character(), key = character(), id = character(), source_row = integer(),
  variable = character(), flag = character(), value = character(),
  severity = character(), action = character(), stringsAsFactors = FALSE
)

as12_flag_rows <- function(cohort, id, source_row, variable, flag, value, index,
                          severity = "flag", action = "Retain; review source") {
  index <- which(!is.na(index) & index)
  if (!length(index)) return(as12_empty_flags())
  if (length(cohort) == 1L) cohort <- rep(cohort, length(id))
  data.frame(cohort = cohort[index], key = paste(cohort[index], id[index], sep = "::"),
    id = id[index], source_row = as.integer(source_row[index]), variable = variable,
    flag = flag, value = as.character(value[index]), severity = severity,
    action = action, stringsAsFactors = FALSE)
}

as12_qc_stop <- function(audit, cfg, message = "Input QC failed; correct the source before rerunning") {
  path <- csv_out(audit, cfg, "qc_failure_audit", private = TRUE)
  stop(paste0(message, ". Private audit: ", path), call. = FALSE)
}

as12_schema_check <- function(raw, required, cohort, cfg) {
  absent <- setdiff(required, names(raw))
  extra <- setdiff(names(raw), required)
  duplicate <- unique(names(raw)[duplicated(names(raw))])
  if (!length(absent) && !length(extra) && !length(duplicate) && nrow(raw) > 0L) return(invisible(TRUE))
  issues <- c(paste0("missing:", absent), paste0("unmapped:", extra), paste0("duplicate:", duplicate))
  if (!nrow(raw)) issues <- c(issues, "empty_workbook")
  # paste0 with an empty vector may return a prefix on older R versions.
  issues <- issues[!issues %in% c("missing:", "unmapped:", "duplicate:")]
  audit <- data.frame(cohort = cohort, key = NA_character_, id = NA_character_,
    source_row = NA_integer_, variable = issues, flag = "source_schema_invalid",
    value = NA_character_, severity = "error", action = "Stop; resolve source schema",
    stringsAsFactors = FALSE)
  as12_qc_stop(audit, cfg)
}

# Numeric boundaries are applied after recorded whole-column unit harmonisation.
# These checks flag implausible measurements. The limits are specific to this workflow.
as12_plausibility_rules <- function(cfg) {
  variables <- c("age","height","weight","BMI","FEV1_FVC",
    "FEV1_pp","PEF_pp","MEF75_pp","MMEF_pp","MEF50_pp","MEF25_pp")
  kind <- ifelse(grepl("_pp$",variables),"percent_predicted",variables)
  b <- cfg$plausibility_bounds
  data.frame(variable=variables,
    lower=vapply(kind,function(k)b[[k]][1],numeric(1)),
    upper=vapply(kind,function(k)b[[k]][2],numeric(1)),
    lower_inclusive=!kind %in% c("age","FEV1_FVC","percent_predicted"),
    upper_inclusive=TRUE,
    rationale=ifelse(kind=="FEV1_FVC","Mathematical ratio domain",
      "Prespecified empirical plausibility boundary; not a normal range or universal physiological limit"),
    action="Convert out-of-range predictor to NA; audit original; independently verify eligibility",
    stringsAsFactors=FALSE)
}
as12_outside_rule <- function(x, rule) {
  assert(nrow(rule)==1L,"Expected exactly one plausibility rule")
  !is.na(x) & (!is.finite(x) |
    (if (rule$lower_inclusive) x < rule$lower else x <= rule$lower) |
    (if (rule$upper_inclusive) x > rule$upper else x >= rule$upper))
}
as12_sad_status <- function(d) {
  z <- d[c("MMEF_pp","MEF50_pp","MEF25_pp")]
  low <- rowSums(z < 65,na.rm=TRUE); missing <- rowSums(is.na(z))
  ifelse(low>=2,"confirmed",ifelse(low+missing<2,"failed","uncertain"))
}

qc_primary_cohort <- function(raw, cohort, cfg) {
  mapping <- as12_primary_fields()
  as12_schema_check(raw,names(mapping),cohort,cfg)
  d <- raw[names(mapping)];names(d)<-unname(mapping)
  d$id<-trimws(as.character(d$id));d$source_row<-seq_len(nrow(d))+1L
  flags<-errors<-list()
  add <- function(variable,flag,index,value=d[[variable]],error=FALSE,
    action=if(error) "Stop; resolve source data" else "Retain; review source") {
    rows<-as12_flag_rows(cohort,d$id,d$source_row,variable,flag,value,index,
      if(error) "error" else "flag",action)
    if(nrow(rows)) {
      if(error) errors[[length(errors)+1L]]<<-rows else flags[[length(flags)+1L]]<<-rows
    }
  }
  add("id","missing_identity",as12_missing(d$id),error=TRUE)
  add("id","duplicate_identity",duplicated(d$id)|duplicated(d$id,fromLast=TRUE),error=TRUE)
  for(v in setdiff(unname(mapping),"id")) {
    z<-as12_numeric(d[[v]])
    protected<-v %in% c("y","followup_years")
    add(v,if(protected) "invalid_protected_field" else "invalid_numeric_to_NA",z$invalid,
      value=d[[v]],error=protected,
      action=if(protected) "Stop; never impute outcome or follow-up" else "Convert predictor to NA; original retained in audit")
    z$value[z$invalid]<-NA_real_;d[[v]]<-z$value
  }
  obs<-d$FEV1_FVC[!is.na(d$FEV1_FVC)]
  if(length(obs)&&all(obs>=50&obs<=100)) {
    add("FEV1_FVC","percent_to_fraction",!is.na(d$FEV1_FVC),action="Divide whole source column by 100; original audited")
    d$FEV1_FVC<-d$FEV1_FVC/100
  }
  obs<-d$height[!is.na(d$height)]
  if(length(obs)&&all(obs>=0.5&obs<=3)) {
    add("height","metres_to_centimetres",!is.na(d$height),action="Multiply whole source column by 100; original audited")
    d$height<-d$height*100
  }
  rules<-as12_plausibility_rules(cfg)
  for(v in intersect(rules$variable,names(d))) {
    bad<-as12_outside_rule(d[[v]],rules[rules$variable==v,,drop=FALSE])
    add(v,"implausible_to_NA",bad,action="Convert to NA under prespecified QC boundary; no row deletion")
    d[[v]][bad]<-NA_real_
  }
  for(v in c("PRISm","gender","smoking","y")) {
    allowed<-if(v=="smoking")0:2 else 0:1
    bad<-!is.na(d[[v]])&!d[[v]] %in% allowed
    add(v,if(v=="y")"invalid_outcome_code" else "invalid_category_to_NA",bad,error=v=="y",
      action=if(v=="y")"Stop; never impute outcome" else "Convert invalid source code to NA")
    if(v!="y")d[[v]][bad]<-NA_real_
  }
  # Eligibility must remain verifiable using observed, cleaned measurements.
  for(v in c("age","FEV1_FVC","y","followup_years"))
    add(v,"missing_eligibility_or_endpoint_field",is.na(d[[v]]),error=TRUE)
  add("age","adult_eligibility_failure",d$age<18,error=TRUE)
  add("FEV1_FVC","baseline_fixed_ratio_obstruction",d$FEV1_FVC<0.7-1e-10,error=TRUE)
  add("followup_years","followup_below_one_year",d$followup_years<1,error=TRUE)
  add("followup_years","followup_above20years",d$followup_years>20)
  sad_n<-rowSums(d[c("MMEF_pp","MEF50_pp","MEF25_pp")]<65,na.rm=TRUE)
  status<-as12_sad_status(d)
  add("SAD_definition","observed_SAD_eligibility_failed",status=="failed",value=status,error=TRUE)
  add("SAD_definition","observed_SAD_eligibility_uncertain",status=="uncertain",value=status,error=TRUE)
  d$BMI<-d$weight/(d$height/100)^2
  bad<-as12_outside_rule(d$BMI,rules[rules$variable=="BMI",,drop=FALSE])
  add("BMI","implausible_to_NA",bad,action="Convert derived BMI to NA; do not back-calculate height or weight")
  d$BMI[bad]<-NA_real_
  for(v in grep("_pp$",names(d),value=TRUE))
    add(v,"percent_predicted_above250_retained",d[[v]]>250,action="Within configured hard boundary; retain unchanged")
  prism_disagreement<-!is.na(d$PRISm)&!is.na(d$FEV1_pp)&d$PRISm!=as.integer(d$FEV1_pp<80)
  add("PRISm","PRISm_disagrees_with_FEV1pp_below80",prism_disagreement)
  if(length(errors))as12_qc_stop(bind_rows(c(flags,errors)),cfg)
  d$y<-as.integer(d$y);d$PRISm<-as.integer(d$PRISm)
  d$gender<-factor(d$gender,levels=0:1);d$smoking<-factor(d$smoking,levels=0:2)
  d$cohort<-cohort;d$key<-paste(cohort,d$id,sep="::")
  list(data=d,flags=if(length(flags))bind_rows(flags) else as12_empty_flags(),
    sad_n=sad_n,prism_disagreement=prism_disagreement)
}

as12_read_lln <- function(raw, all, cfg) {
  as12_schema_check(raw, as12_lln_fields(), "lln", cfg)
  aux <- raw
  aux$source_row <- seq_len(nrow(aux)) + 1L
  aux$id <- trimws(as.character(aux$id))
  aux$source_cohort <- trimws(as.character(aux$cohort))
  cohort_map <- c(community_dev = "development", community_ext = "community", hospital = "hospital")
  aux$cohort <- unname(cohort_map[aux$source_cohort])
  errors <- flags <- list()
  add <- function(variable, flag, index, value = aux[[variable]], error = FALSE,
                  action = if (error) "Stop; resolve auxiliary-source discrepancy" else "Retain; document limitation") {
    rows <- as12_flag_rows(aux$cohort, aux$id, aux$source_row, variable, flag, value, index,
                          if (error) "error" else "flag", action)
    if (nrow(rows)) {
      if (error) errors[[length(errors) + 1L]] <<- rows else flags[[length(flags) + 1L]] <<- rows
    }
  }
  add("cohort", "unrecognised_lln_cohort", is.na(aux$cohort), value = aux$source_cohort, error = TRUE)
  add("id", "missing_lln_identity", as12_missing(aux$id), error = TRUE)
  aux$key <- paste(aux$cohort, aux$id, sep = "::")
  add("key", "duplicate_lln_identity", duplicated(aux$key) | duplicated(aux$key, fromLast = TRUE), error = TRUE)
  numeric_fields <- setdiff(as12_lln_fields(), c("dataset", "cohort", "id", "gli_ethnicity"))
  for (v in numeric_fields) {
    converted <- as12_numeric(aux[[v]])
    add(v, "nonnumeric_or_nonfinite", converted$invalid, value = aux[[v]], error = TRUE)
    aux[[v]] <- converted$value
    add(v, "missing_lln_audit_field", is.na(aux[[v]]), error = TRUE)
  }
  for (v in c("dataset", "gli_ethnicity")) add(v, "missing_lln_descriptor", as12_missing(aux[[v]]), error = TRUE)
  for (v in c("baseline_FEV1_FVC", "outcome_FEV1_FVC", "outcome_FEV1_FVC_LLN")) {
    observed <- aux[[v]][!is.na(aux[[v]])]
    if (length(observed) && all(observed > 1 & observed <= 100)) {
      add(v, "percent_to_fraction", !is.na(aux[[v]]),
          action = "Divide supplied ratio by 100; retain original in private audit")
      aux[[v]] <- aux[[v]] / 100
    }
    add(v, "invalid_ratio", aux[[v]] <= 0 | aux[[v]] > 1, error = TRUE)
  }
  # Supplied LLN-defining measurements are audited, never imputed to manufacture a label.
  rules<-as12_plausibility_rules(cfg)
  for(pair in list(c("baseline_age","age"),c("outcome_age","age"),c("height_cm","height")))
    add(pair[1],"implausible_LLN_defining_measurement",as12_outside_rule(aux[[pair[1]]],
      rules[rules$variable==pair[2],,drop=FALSE]),error=TRUE)
  add("baseline_age","LLN_adult_eligibility_failure",aux$baseline_age<18,error=TRUE)
  add("outcome_time_year","LLN_followup_below_one_year",aux$outcome_time_year<1,error=TRUE)
  for (v in c("fixed_070_AFO", "fixed_070_AFO_recomputed", "GLI_LLN_AFO", "baseline_fixed_070_AFO", "gender_raw"))
    add(v, "invalid_binary_code", !is.na(aux[[v]]) & !aux[[v]] %in% 0:1, error = TRUE)
  add("gender_gli", "invalid_GLI_sex_code", !is.na(aux$gender_gli) & !aux$gender_gli %in% 1:2, error = TRUE)
  add("gender_gli", "raw_to_GLI_sex_code_disagreement", aux$gender_gli != ifelse(aux$gender_raw == 1, 1, 2), error = TRUE)
  add("outcome_age", "outcome_age_arithmetic_disagreement", abs(aux$outcome_age - aux$baseline_age - aux$outcome_time_year) > 1e-8, error = TRUE)
  add("fixed_070_AFO_recomputed", "fixed_ratio_arithmetic_disagreement", aux$fixed_070_AFO_recomputed != as.integer(aux$outcome_FEV1_FVC < 0.7), error = TRUE)
  add("GLI_LLN_AFO", "supplied_LLN_threshold_arithmetic_disagreement", aux$GLI_LLN_AFO != as.integer(aux$outcome_FEV1_FVC < aux$outcome_FEV1_FVC_LLN), error = TRUE)
  add("baseline_fixed_070_AFO", "baseline_fixed_ratio_arithmetic_disagreement", aux$baseline_fixed_070_AFO != as.integer(aux$baseline_FEV1_FVC < 0.7), error = TRUE)
  add("key", "LLN_identity_absent_from_primary", !aux$key %in% all$key, error = TRUE)
  missing_keys <- which(!all$key %in% aux$key)
  if (length(missing_keys)) errors[[length(errors) + 1L]] <- as12_flag_rows(
    all$cohort, all$id, all$source_row, "key", "primary_identity_absent_from_LLN", all$key,
    !all$key %in% aux$key, "error", "Stop; resolve identity linkage")
  if (length(errors)) as12_qc_stop(bind_rows(errors), cfg)
  # Align every comparison by cohort-qualified identity, never by row order.
  idx <- match(aux$key, all$key)
  primary <- all[idx, , drop = FALSE]
  dataset_map <- c(development = "02 Development", community = "03 Community validation", hospital = "01 Hospital validation")
  add("dataset", "dataset_cohort_disagreement", trimws(aux$dataset) != unname(dataset_map[aux$cohort]), error = TRUE)
  pairs <- list(c("baseline_FEV1_FVC", "FEV1_FVC"), c("baseline_age", "age"),
                c("height_cm", "height"), c("gender_raw", "gender"), c("outcome_time_year", "followup_years"))
  for (pair in pairs) {
    main <- as.numeric(as.character(primary[[pair[2]]]))
    add(pair[1], "primary_auxiliary_identity_attribute_disagreement",
        !is.na(main) & abs(aux[[pair[1]]] - main) > 1e-8, error = TRUE)
    add(pair[1], "identity_attribute_comparison_unavailable", is.na(main),
        action = "Primary predictor remains missing; use training-only imputation if eligible")
  }
  add("fixed_070_AFO", "primary_auxiliary_endpoint_disagreement", aux$fixed_070_AFO != primary$y, error = TRUE)
  add("fixed_070_AFO_recomputed", "primary_recomputed_endpoint_disagreement", aux$fixed_070_AFO_recomputed != primary$y, error = TRUE)
  add("baseline_fixed_070_AFO", "baseline_fixed_ratio_obstruction", aux$baseline_fixed_070_AFO != 0, error = TRUE)
  if (length(errors)) as12_qc_stop(bind_rows(errors), cfg)
  aux <- aux[match(all$key, aux$key), , drop = FALSE]
  rownames(aux) <- NULL
  aux$GLI_LLN_AFO <- as.integer(aux$GLI_LLN_AFO)
  aux$identity_verified <- TRUE
  aux$primary_endpoint_verified <- TRUE
  aux$LLN_supplied_threshold_arithmetic_verified <- TRUE
  list(linkage = aux, flags = if (length(flags)) bind_rows(flags) else as12_empty_flags())
}

# The forest sees baseline candidate X only. No outcome, identity or cohort enters

# are retained so every resampling training partition refits its own imputer.
as12_predictor_frame <- function(data,predictors,categorical,allowed,rules) {
  assert(all(predictors %in% names(data)),"Preprocessing predictor columns are missing")
  x<-as.data.frame(data[predictors]);rownames(x)<-NULL
  for(v in predictors) {
    blank<-as12_missing(x[[v]])
    if(v %in% categorical) {
      z<-trimws(as.character(x[[v]]));z[blank]<-NA_character_
      assert(all(z[!blank] %in% allowed[[v]]),paste("Unclean category in",v))
      x[[v]]<-factor(z,levels=allowed[[v]])
    } else {
      z<-as12_numeric(x[[v]])
      assert(!any(z$invalid),paste("Unclean nonnumeric or nonfinite predictor:",v))
      rule<-rules[rules$variable==v,,drop=FALSE]
      assert(nrow(rule)==1L&&!any(as12_outside_rule(z$value,rule)),paste("Unclean out-of-range predictor:",v))
      x[[v]]<-z$value
    }
  }
  x
}
fit_preprocessor <- function(data,cfg) {
  predictors<-cfg$candidates
  forbidden<-c("y","lln_y","id","key","cohort","source_row","followup_years","PRISm")
  assert(length(predictors)>1L&&!anyDuplicated(predictors)&&!any(predictors %in% forbidden),"Invalid imputation predictor list")
  categorical<-intersect(cfg$categorical,predictors)
  allowed<-list(gender=c("0","1"),smoking=c("0","1","2"))
  assert(all(categorical %in% names(allowed)),"Categorical predictor lacks fixed code dictionary")
  rules<-as12_plausibility_rules(cfg)
  x<-as12_predictor_frame(data,predictors,categorical,allowed,rules)
  assert(nrow(x)>=10L,"Too few original training observations for RF imputation")
  nmiss<-vapply(x,function(z)sum(is.na(z)),integer(1))
  assert(all(nmiss<nrow(x)),paste("All-missing training predictor:",paste(names(nmiss)[nmiss==nrow(x)],collapse=",")))
  settings<-list(engine="missForestPredict",num.trees=cfg$rf_impute_trees,
    maxiter=cfg$rf_impute_maxiter,fixed_maxiter=TRUE,initialization="median/mode",
    num.threads=cfg$rf_impute_threads,respect.unordered.factors="order",
    categorical_class_weights="missForestPredict default: inverse training class frequency")
  key<-hash_object(list(x,settings,rules,cfg$seed))
  if(identical(.as12_preprocess_cache$key,key))return(.as12_preprocess_cache$prep)
  seed<-as.integer((as.double(strtoi(substr(key,1,7),16L))+cfg$seed)%%2147483646)+1L
  # Isolate the imputer RNG from downstream fold assignment and model randomness.
  had_seed<-exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
  if(had_seed)old_seed<-get(".Random.seed",envir=.GlobalEnv)
  old_kind<-RNGkind()
  on.exit({do.call(RNGkind,as.list(old_kind));
    if(had_seed)assign(".Random.seed",old_seed,envir=.GlobalEnv)
    else if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)},add=TRUE)
  set_seed(seed)
  distinct<-vapply(x,function(z)length(unique(z[!is.na(z)])),integer(1))
  constants<-names(distinct)[distinct==1L];active<-setdiff(predictors,constants)
  # A constant has one identifiable observed value. It cannot be a RF response;
  # its explicit constant fill is reported, not used as an error fallback.
  fill<-lapply(x,function(z)if(is.factor(z))names(which.max(table(z))) else stats::median(z,na.rm=TRUE))
  if(!isTRUE(cfg$multi_target) && identical(active,predictors) && all(nmiss[names(nmiss)!="MEF50_pp"]==0) && "MEF50_pp" %in% active){
    obs<-!is.na(x$MEF50_pp)
    obj<-ranger::ranger(x=x[obs,setdiff(active,"MEF50_pp"),drop=FALSE], y=x$MEF50_pp[obs],
          num.trees=cfg$rf_impute_trees,num.threads=1L,respect.unordered.factors="order",seed=seed)
    prep<-list(predictors=predictors,categorical=categorical,allowed_levels=allowed[categorical],
      fill=fill,training_n=nrow(x),training_missing=nmiss,constant_variables=constants,
      active_variables=active,rules=rules,rf_settings=settings,seed=seed,
      training_predictor_hash=hash_object(x),rf_object=obj,method="Single numeric target with complete auxiliary variables")
    .as12_preprocess_cache$key<-key;.as12_preprocess_cache$prep<-prep
    return(prep)
  }
  obj<-NULL
  if(length(active)) {
    assert(length(active)>=2L,"RF imputation requires at least two varying predictors")
    obj<-missForestPredict::missForest(xmis=x[active],
      maxiter=cfg$rf_impute_maxiter,fixed_maxiter=TRUE,
      var_weights=setNames(rep(1/length(active),length(active)),active),
      initialization="median/mode",save_models=TRUE,verbose=FALSE,
      num.trees=cfg$rf_impute_trees,num.threads=cfg$rf_impute_threads,
      respect.unordered.factors="order",seed=seed)
    assert(!anyNA(obj$ximp),"RF training imputation failed to fill missing values")
    assert(setequal(obj$impute_sequence,active),"RF skipped a varying predictor; resolve insufficient usable observations")
    fill[active]<-obj$init[active]
  }
  prep<-list(predictors=predictors,categorical=categorical,allowed_levels=allowed[categorical],
    fill=fill,training_n=nrow(x),training_missing=nmiss,constant_variables=constants,
    active_variables=active,rules=rules,rf_settings=settings,seed=seed,
    training_predictor_hash=hash_object(x),rf_object=obj,
    method="Training-only iterative random-forest single imputation; median/mode initialisation; explicit constant-column fill")
  .as12_preprocess_cache$key<-key;.as12_preprocess_cache$prep<-prep
  prep
}
apply_preprocessor <- function(data,prep) {
  x<-as12_predictor_frame(data,prep$predictors,prep$categorical,prep$allowed_levels,prep$rules)
  out<-data
  if(!nrow(x))return(out)
  # Always replay saved training forests; no refitting or validation-set statistics.
  imputed<-x
  if(inherits(prep$rf_object,"ranger")){
    others<-setdiff(prep$active_variables,"MEF50_pp")
    stopifnot(!anyNA(x[others]))
    i<-which(is.na(x$MEF50_pp))
    if(length(i))imputed$MEF50_pp[i]<-predict(prep$rf_object,x[i,others,drop=FALSE],num.threads=1L)$predictions
  } else
  if(length(prep$active_variables)&&anyNA(x[prep$active_variables])) {
    imputed[prep$active_variables]<-missForestPredict::missForestPredict(
      prep$rf_object,newdata=x[prep$active_variables])
  }
  for(v in prep$constant_variables)imputed[[v]][is.na(imputed[[v]])]<-prep$fill[[v]]
  for(v in prep$predictors) {
    missing<-is.na(x[[v]])
    z<-if(v %in% prep$categorical)as.character(imputed[[v]]) else as.numeric(imputed[[v]])
    # Reassign only originally missing cells, preserving all observed values.
    observed<-if(v %in% prep$categorical)as.character(x[[v]]) else x[[v]]
    observed[missing]<-z[missing]
    out[[v]]<-if(v %in% prep$categorical)factor(observed,levels=prep$allowed_levels[[v]]) else observed
  }
  checked<-as12_predictor_frame(out,prep$predictors,prep$categorical,prep$allowed_levels,prep$rules)
  assert(!anyNA(checked),"Imputation left missing or invalid predictor values")
  out
}
as12_imputation_audit <- function(data,prep,cfg,label) {
  filled<-apply_preprocessor(data,prep)
  summary<-data.frame(dataset=label,variable=prep$predictors,n=nrow(data),
    missing_before=vapply(data[prep$predictors],function(x)sum(is.na(x)),integer(1)),
    missing_after=vapply(filled[prep$predictors],function(x)sum(is.na(x)),integer(1)),
    method=ifelse(prep$predictors %in% prep$constant_variables,"Training constant","Saved training RF"),
    stringsAsFactors=FALSE)
  rows<-lapply(prep$predictors,function(v) {
    ii<-which(is.na(data[[v]]));if(!length(ii))return(NULL)
    data.frame(key=data$key[ii],variable=v,imputed_value=as.character(filled[[v]][ii]),
      dataset=label,stringsAsFactors=FALSE)
  })
  cells<-bind_rows(rows)
  if(nrow(cells))csv_out(cells,cfg,paste0(label,"_imputed_cells"),private=TRUE)
  csv_out(summary,cfg,paste0(label,"_imputation_summary"))
  summary
}
as12_imputation_selftest <- function(cfg) {
  # Small generated fixture; never included in research results.
  n<-60L;i<-seq_len(n)
  d<-data.frame(age=40+i%%30,gender=factor(i%%2,levels=0:1),BMI=20+(i%%13)/2,
    smoking=factor(i%%3,levels=0:2),FEV1_FVC=.72+(i%%15)/100,
    FEV1_pp=70+i%%50,PEF_pp=75+i%%40,MEF75_pp=50+i%%60,
    MMEF_pp=25+i%%35,MEF50_pp=30+i%%45,MEF25_pp=20+i%%35)
  sc<-cfg;sc$rf_impute_trees<-100L;sc$rf_impute_maxiter<-2L
  pr<-fit_preprocessor(d,sc);test<-d[1:3,,drop=FALSE]
  test$MEF50_pp[1]<-NA_real_;test$gender[2]<-NA
  ans<-apply_preprocessor(test,pr)
  one<-apply_preprocessor(test[1,,drop=FALSE],pr)
  assert(!anyNA(ans[sc$candidates])&&isTRUE(all.equal(ans$MEF50_pp[1],one$MEF50_pp[1])),
    "RF engine preflight failed: new-pattern or batch-invariance test")
  changed<-d;changed$MEF50_pp[1]<-NA_real_
  fitted<-fit_preprocessor(changed,sc);replay<-apply_preprocessor(changed,fitted)
  assert(isTRUE(all.equal(replay$MEF50_pp,fitted$rf_object$ximp$MEF50_pp,tolerance=1e-10)),
    "RF engine preflight failed: training replay differs")
  cat("RF_IMPUTATION_ENGINE_PREFLIGHT: PASS (synthetic fixture only)\n")
  invisible(TRUE)
}

as12_source_missingness <- function(raw, cohort, source, mapping) {
  data.frame(cohort = cohort, source = source, source_field = names(raw),
    variable = unname(mapping[names(raw)]), n = as.integer(nrow(raw)),
    nonmissing = vapply(raw, function(x) sum(!as12_missing(x)), integer(1)),
    missing = vapply(raw, function(x) sum(as12_missing(x)), integer(1)),
    stringsAsFactors = FALSE)
}

as12_field_dictionary <- function(cohorts) {
  fields <- as12_primary_fields()
  units <- c(id = "identifier", PRISm = "code", gender = "source code", smoking = "source code",
    age = "years", weight = "kg", height = "cm", FEV1_pp = "% predicted", FEV1_FVC = "fraction",
    PEF_pp = "% predicted", MEF75_pp = "% predicted", MMEF_pp = "% predicted",
    MEF50_pp = "% predicted", MEF25_pp = "% predicted", y = "0/1", followup_years = "years")
  critical <- c("id", "age", "FEV1_FVC", "y", "followup_years")
  rows <- lapply(cohorts, function(co) data.frame(source = co, source_field = names(fields),
    variable = unname(fields), unit = unname(units[fields]),
    allowed_values = ifelse(fields %in% c("gender", "PRISm", "y"), "0,1", ifelse(fields == "smoking", "0,1,2", "")),
    role = ifelse(fields == "y", "observed_followup_endpoint", ifelse(fields %in% c("id", "followup_years"), "identity_or_followup", "baseline")),
    missing_rule = ifelse(fields %in% critical, "Must be observed; never impute for eligibility or endpoints", "Apply QC-to-NA; candidate predictors use training-only RF; SAD eligibility requires observed confirmation"),
    derivation = ifelse(fields == "FEV1_FVC", "Supplied ratio; absolute FEV1 and FVC unavailable for quotient QC",
      ifelse(fields == "smoking", "Supplied 0/1/2 codes; narrative category key not present in source",
      ifelse(fields == "gender", "Supplied 0/1 codes; LLN file cross-maps raw 0 to GLI 2 and raw 1 to GLI 1", "Supplied source field"))),
    stringsAsFactors = FALSE))
  aux <- as12_lln_fields()
  rows[[length(rows) + 1L]] <- data.frame(source = "lln", source_field = aux,
    variable = ifelse(aux == "GLI_LLN_AFO", "lln_y", aux), unit = ifelse(grepl("FEV1_FVC", aux), "fraction",
      ifelse(grepl("age|time_year", aux), "years", ifelse(aux == "height_cm", "cm", "code_or_label"))),
    allowed_values = ifelse(aux %in% c("gender_raw", "fixed_070_AFO", "fixed_070_AFO_recomputed", "GLI_LLN_AFO", "baseline_fixed_070_AFO"), "0,1", ifelse(aux == "gender_gli", "1,2", "")),
    role = ifelse(aux == "GLI_LLN_AFO", "alternative_followup_endpoint", "identity_and_supplied_endpoint_audit"),
    missing_rule = "Must be observed for auxiliary-source audit; never impute endpoint",
    derivation = ifelse(aux %in% c("GLI_LLN_AFO", "outcome_FEV1_FVC_LLN"),
      "Supplied LLN values; check comparison arithmetic only; GLI norms not independently recalculated",
      ifelse(aux == "baseline_fixed_070_AFO", "Fixed-ratio baseline status only; baseline LLN status is unavailable", "Supplied auxiliary field")),
    stringsAsFactors = FALSE)
  rows[[length(rows) + 1L]] <- data.frame(source = "derived", source_field = c("weight,height", "cohort,ID", "workbook row"),
    variable = c("BMI", "key", "source_row"), unit = c("kg/m^2", "identifier", "row number"),
    allowed_values = "", role = c("baseline_candidate", "identity", "provenance"),
    missing_rule = c("Missing if weight or height missing; training-only RF if needed; height and weight are not separately imputed", "Must be observed", "Always generated"),
    derivation = c("weight/(height/100)^2 after height conversion to centimetres", "cohort::ID", "Data row index plus header row"), stringsAsFactors = FALSE)
  bind_rows(rows)
}

step02_main <- function(cfg) {
  if(isTRUE(cfg$rf_impute_selftest))as12_imputation_selftest(cfg)
  cohort_names <- c("development", "community", "hospital")
  assert(all(c(cohort_names, "lln") %in% names(cfg$input_paths)), "Four named input paths are required")
  assert(all(file.exists(cfg$input_paths[c(cohort_names, "lln")])), "One or more source workbooks do not exist")
  imported <- raw <- missing <- list()
  for (co in cohort_names) {
    raw[[co]] <- as.data.frame(readxl::read_excel(cfg$input_paths[[co]], sheet = 1,
      col_types = "text", .name_repair = "minimal"), stringsAsFactors = FALSE)
    imported[[co]] <- qc_primary_cohort(raw[[co]], co, cfg)
    missing[[co]] <- as12_source_missingness(raw[[co]], co, co, as12_primary_fields())
  }
  cohorts <- lapply(imported, `[[`, "data")
  all <- bind_rows(cohorts)
  raw$lln <- as.data.frame(readxl::read_excel(cfg$input_paths[["lln"]], sheet = "Patient_Level",
    col_types = "text", .name_repair = "minimal"), stringsAsFactors = FALSE)
  linked <- as12_read_lln(raw$lln, all, cfg)
  all$lln_y <- linked$linkage$GLI_LLN_AFO
  for (co in cohort_names) {
    cohorts[[co]] <- all[all$cohort == co, , drop = FALSE]
    rownames(cohorts[[co]]) <- NULL
  }
  # Link and verify the full hospital extract before applying the record restriction.
  full_hospital <- cohorts$hospital
  f <- cfg$input_paths[["history"]]
  assert(length(readxl::excel_sheets(f))==2L,"The history workbook must have two worksheets")
  sets <- lapply(1:2,function(i) {
    z <- as.data.frame(readxl::read_excel(f,sheet=i,col_types="text",.name_repair="minimal"))
    qc_primary_cohort(z,"hospital",cfg)$data
  })
  classified <- bind_rows(sets)
  assert(!anyDuplicated(classified$key) && setequal(full_hospital$key,classified$key),
         "The two hospital worksheets must partition the original cohort by ID")
  original <- full_hospital[match(classified$key,full_hospital$key),]
  for(v in c(cfg$candidates,"height","weight","PRISm","followup_years","y"))
    assert(isTRUE(all.equal(original[[v]],classified[[v]],tolerance=1e-8)),
           paste("Hospital extracts differ for",v))
  use <- full_hospital$key %in% sets[[1]]$key
  assert(any(use) && any(!use),"Both hospital strata are required")
  cohorts$hospital <- full_hospital[use,,drop=FALSE]
  rownames(cohorts$hospital) <- NULL
  history <- list(full=full_hospital,without_record=cohorts$hospital,
                  with_record=full_hospital[!use,,drop=FALSE])
  hospital_flow <- data.frame(group=names(history),
     n=vapply(history,nrow,integer(1)),events=vapply(history,function(d)sum(d$y),numeric(1)))
  csv_out(hospital_flow,cfg,"hospital_flow")
  all <- bind_rows(cohorts)
  auxiliary_mapping <- setNames(as12_lln_fields(), as12_lln_fields())
  auxiliary_mapping[["GLI_LLN_AFO"]] <- "lln_y"
  missing$lln <- as12_source_missingness(raw$lln, "all_cohorts", "lln", auxiliary_mapping)
  missing$derived <- bind_rows(lapply(cohort_names, function(co) data.frame(cohort = co,
    source = "derived", source_field = "weight,height", variable = "BMI", n = nrow(cohorts[[co]]),
    nonmissing = sum(!is.na(cohorts[[co]]$BMI)), missing = sum(is.na(cohorts[[co]]$BMI)), stringsAsFactors = FALSE)))
  qc_flags <- bind_rows(c(lapply(imported, `[[`, "flags"), list(linked$flags)))
  if (!nrow(qc_flags)) qc_flags <- as12_empty_flags()
  qc_flag_summary <- if (nrow(qc_flags)) {
    stats::aggregate(list(n = rep.int(1L, nrow(qc_flags))),
      qc_flags[c("cohort", "variable", "flag", "severity", "action")], sum)
  } else data.frame(cohort = character(), variable = character(), flag = character(),
    severity = character(), action = character(), n = integer(), stringsAsFactors = FALSE)
  qc_counts <- bind_rows(lapply(cohort_names, function(co) {
    d <- cohorts[[co]]
    pp <- grep("_pp$", names(d), value = TRUE)
    data.frame(cohort = co, imported = nrow(raw[[co]]), eligible = nrow(d), excluded = nrow(raw[[co]])-nrow(d),
      n = nrow(d), events = sum(d$y), lln_events = sum(d$lln_y), event_rate = mean(d$y),
      lln_event_rate = mean(d$lln_y), sad_violations = sum(imported[[co]]$sad_n < 2),
      PRISm_disagreements = sum(imported[[co]]$prism_disagreement,na.rm=TRUE),
      percent_predicted_above250 = sum(rowSums(d[pp] > 250, na.rm = TRUE) > 0),
      missing_predictor_cells = sum(is.na(d[cfg$candidates])),
      qc_to_NA_cells = sum(imported[[co]]$flags$flag %in% c("implausible_to_NA","invalid_numeric_to_NA","invalid_category_to_NA")),
      mean_followup = mean(d$followup_years), min_followup = min(d$followup_years),
      max_followup = max(d$followup_years), ratio_volume_check = "Unavailable: no absolute FEV1 or FVC",
      baseline_LLN_status = "Unavailable: do not infer absence of baseline LLN obstruction",
      target_description = "Observed follow-up AFO label; follow-up varies, not a fixed three-year target",
      stringsAsFactors = FALSE)
  }))
  provenance <- bind_rows(lapply(c(cohort_names, "lln"), function(role) {
    path <- cfg$input_paths[[role]]
    data.frame(input_role = role, file = basename(path), sha256 = hash_file(path),
      sheet = if (role == "lln") "Patient_Level" else readxl::excel_sheets(path)[1],
      rows = nrow(raw[[role]]), columns = ncol(raw[[role]]), bytes = unname(file.info(path)$size),
      stringsAsFactors = FALSE)
  }))
  provenance <- rbind(provenance,data.frame(input_role="history",file=basename(f),sha256=hash_file(f),
    sheet=paste(readxl::excel_sheets(f),collapse=" / "),rows=nrow(full_hospital),
    columns=ncol(raw$hospital),bytes=unname(file.info(f)$size),stringsAsFactors=FALSE))
  field_dictionary <- as12_field_dictionary(cohort_names)
  missingness <- bind_rows(missing)
  physiological_rules <- as12_plausibility_rules(cfg)
  cleaned_missingness <- bind_rows(lapply(cohort_names,function(co) {
    d<-cohorts[[co]];vars<-c("height","weight","PRISm",cfg$candidates)
    data.frame(cohort=co,variable=vars,n=nrow(d),
      missing_after_QC=vapply(d[vars],function(x)sum(is.na(x)),integer(1)),
      included_in_RF=vars %in% cfg$candidates,stringsAsFactors=FALSE)
  }))
  csv_out(physiological_rules,cfg,"plausibility_rules")
  csv_out(cleaned_missingness,cfg,"missingness_after_QC")
  csv_out(qc_counts, cfg, "cohort_counts_qc")
  csv_out(missingness, cfg, "source_missingness")
  csv_out(qc_flag_summary, cfg, "qc_flag_summary")
  csv_out(provenance, cfg, "input_provenance")
  csv_out(field_dictionary, cfg, "field_dictionary")
  csv_out(all, cfg, "harmonised_data", private = TRUE)
  csv_out(linked$linkage, cfg, "LLN_identity_linkage", private = TRUE)
  csv_out(qc_flags, cfg, "qc_flags", private = TRUE)
  cat("Primary hospital evaluation uses the first worksheet after verification against the original cohort.\n")
  print(qc_counts[c("cohort", "n", "events", "lln_events", "min_followup", "max_followup")], row.names = FALSE)
  cat("Endpoint: observed follow-up AFO; durations vary by cohort and outcome.\n",
      "Absolute FEV1/FVC volumes unavailable; ratio quotient QC cannot be performed.\n",
      "LLN checks reproduce supplied threshold arithmetic only; no independent GLI recalculation or baseline LLN exclusion.\n", sep = "")
  list(cohorts = cohorts, hospital_history=history,hospital_flow=hospital_flow, qc_counts = qc_counts, missingness = missingness,
       qc_flags = qc_flags, qc_flag_summary = qc_flag_summary, linkage = linked$linkage,
       provenance = provenance, field_dictionary = field_dictionary,
       physiological_rules=physiological_rules, cleaned_missingness=cleaned_missingness)
}

# 03. Baseline summaries
as12_numeric_summary <- function(x) {
  x <- as.numeric(x)
  observed <- x[!is.na(x)]
  assert(all(is.finite(observed)), "Nonfinite value in descriptive summary")
  n <- length(observed)
  q <- if (n) stats::quantile(observed, c(.25, .5, .75), names = FALSE, type = 7) else rep(NA_real_, 3L)
  c(n = length(x), nonmissing = n, missing = sum(is.na(x)),
    mean = if (n) mean(observed) else NA_real_, sd = if (n > 1L) stats::sd(observed) else NA_real_,
    median = q[2], q1 = q[1], q3 = q[3], min = if (n) min(observed) else NA_real_,
    max = if (n) max(observed) else NA_real_)
}

as12_baseline_rows <- function(d, cohort, group, variables) {
  rows <- list()
  codes <- list(gender = c("0", "1"), smoking = c("0", "1", "2"), PRISm = c("0", "1"))
  for (v in variables) {
    if (v %in% names(codes)) {
      x <- as.character(d[[v]])
      nonmissing <- sum(!is.na(x))
      for (level in codes[[v]]) rows[[length(rows) + 1L]] <- data.frame(
        cohort = cohort, group = group, variable = v, level = level, type = "categorical",
        n = as.integer(length(x)), nonmissing = as.integer(nonmissing), missing = as.integer(sum(is.na(x))),
        mean = NA_real_, sd = NA_real_, median = NA_real_, q1 = NA_real_, q3 = NA_real_,
        min = NA_real_, max = NA_real_, count = as.integer(sum(x == level, na.rm = TRUE)),
        percent = if (nonmissing) 100 * sum(x == level, na.rm = TRUE) / nonmissing else NA_real_,
        stringsAsFactors = FALSE)
    } else {
      stats <- as12_numeric_summary(d[[v]])
      rows[[length(rows) + 1L]] <- cbind(data.frame(cohort = cohort, group = group,
        variable = v, level = "", type = "continuous", stringsAsFactors = FALSE),
        as.data.frame(as.list(stats)), data.frame(count = NA_integer_, percent = NA_real_))
    }
  }
  bind_rows(rows)
}

step03_main <- function(cfg) {
  imported <- read_state(cfg, "02")
  cohorts <- imported$cohorts
  cohort_names <- c("development", "community", "hospital")
  assert(all(cohort_names %in% names(cohorts)), "Baseline stage requires all three cohorts")
  variables <- c("age", "gender", "height", "weight", "BMI", "smoking", "FEV1_FVC",
    "FEV1_pp", "PEF_pp", "MEF75_pp", "MMEF_pp", "MEF50_pp", "MEF25_pp", "PRISm")
  assert(length(variables) == 14L && all(cfg$candidates %in% variables), "Fourteen-characteristic baseline contract failed")
  baseline <- followup <- endpoint_counts <- list()
  for (co in cohort_names) {
    d <- cohorts[[co]]
    assert(all(c(variables, "followup_years", "y", "lln_y") %in% names(d)), paste("Missing descriptive fields in", co))
    for (group in c("all", "0", "1")) {
      subset <- if (group == "all") d else d[d$y == as.integer(group), , drop = FALSE]
      baseline[[length(baseline) + 1L]] <- as12_baseline_rows(subset, co, group, variables)
    }
    followup[[length(followup) + 1L]] <- cbind(data.frame(cohort = co, group = "all",
      endpoint = "all", outcome = "all", stringsAsFactors = FALSE),
      as.data.frame(as.list(as12_numeric_summary(d$followup_years))))
    for (endpoint in c("primary", "LLN")) {
      y <- d[[if (endpoint == "primary") "y" else "lln_y"]]
      assert(!anyNA(y) && all(y %in% 0:1), paste("Endpoint cannot be imputed or missing:", co, endpoint))
      endpoint_counts[[length(endpoint_counts) + 1L]] <- data.frame(cohort = co,
        endpoint = endpoint, n = nrow(d), nonmissing = sum(!is.na(y)), missing = sum(is.na(y)),
        events = sum(y == 1), nonevents = sum(y == 0), event_rate = mean(y),
        definition = if (endpoint == "primary") "Supplied observed follow-up AFO label, audited against follow-up FEV1/FVC <0.70" else
          "Supplied observed follow-up LLN AFO label; supplied-threshold arithmetic verified only",
        stringsAsFactors = FALSE)
      for (outcome in c("0", "1")) followup[[length(followup) + 1L]] <- cbind(
        data.frame(cohort = co, group = paste0(endpoint, "_", outcome), endpoint = endpoint,
                   outcome = outcome, stringsAsFactors = FALSE),
        as.data.frame(as.list(as12_numeric_summary(d$followup_years[y == as.integer(outcome)]))))
    }
  }
  baseline <- bind_rows(baseline)
  followup <- bind_rows(followup)
  followup$interpretation <- "Observed follow-up; variable duration; observed binary endpoint"
  endpoint_counts <- bind_rows(endpoint_counts)
  csv_out(baseline, cfg, "baseline_numeric_long")
  csv_out(followup, cfg, "followup_by_cohort_endpoint")
  csv_out(endpoint_counts, cfg, "observed_endpoint_counts")
  cat("Saved all 14 baseline characteristics for every cohort, overall and by observed primary AFO.\n")
  cat("Follow-up summaries retain cohort and endpoint strata; no fixed three-year probability claim.\n")
  list(baseline = baseline, followup = followup, endpoint_counts = endpoint_counts)
}

# 04. Random forest ranking
rank_all <- function(data,cfg,seed) {
  prep<-fit_preprocessor(data,cfg);d<-apply_preprocessor(data,prep)
  x<-d[cfg$candidates];set_seed(seed)
  rf<-randomForest::randomForest(x=x,y=factor(d$y,levels=0:1),ntree=cfg$rf_trees,
    mtry=max(1L,floor(sqrt(ncol(x)))),importance=FALSE,keep.forest=FALSE)
  imp<-randomForest::importance(rf,type=2,scale=FALSE)[,1]
  assert(setequal(names(imp),cfg$candidates)&&all(is.finite(imp)),"RF did not return every candidate importance")
  ord<-order(-imp,names(imp));data.frame(variable=names(imp)[ord],importance=unname(imp[ord]),rank=seq_along(imp),row.names=NULL)
}
step04_main <- function(cfg) {
  input<-read_state(cfg,"02");read_state(cfg,"03");d<-input$cohorts$development
  ranking<-rank_all(d,cfg,cfg$seed+4000L)
  key<-hash_object(list(cfg$signature,d,cfg$ranking_bootstrap,"full_ranking"))
  saved<-checkpoint_get(cfg,"rf_ranking_bootstrap",key);boots<-if(is.null(saved))list()else saved
  for(b in seq_len(cfg$ranking_bootstrap)) {
    if(length(boots)>=b&&!is.null(boots[[b]]))next
    set_seed(cfg$seed+4100L+b);ix<-sample.int(nrow(d),nrow(d),replace=TRUE)
    rb<-rank_all(d[ix,,drop=FALSE],cfg,cfg$seed+5000L+b);rb$replicate<-b;boots[[b]]<-rb
    if(b%%10L==0L||b==cfg$ranking_bootstrap){checkpoint_put(boots,cfg,"rf_ranking_bootstrap",key);cat("RF stability",b,"/",cfg$ranking_bootstrap,"\n");flush.console()}
  }
  long<-bind_rows(boots)
  for(v in ranking$variable){ii<-which(ranking$variable==v);z<-long[long$variable==v,]
    ranking$lower[ii]<-unname(quantile(z$importance,.025));ranking$upper[ii]<-unname(quantile(z$importance,.975))
    ranking$mean_rank[ii]<-mean(z$rank);ranking$top3_frequency[ii]<-mean(z$rank<=3)}
  csv_out(ranking,cfg,"RF_all_candidate_ranking");csv_out(long,cfg,"RF_ranking_bootstrap_replicates")
  csv_out(data.frame(variable=cfg$candidates,in_candidate_pool=TRUE,displayed_in_ranking=TRUE,
    maximum_parsimony_k=length(cfg$candidates)),cfg,"complete_candidate_coverage")
  print(ranking,row.names=FALSE)
  list(ranking=ranking,bootstrap_ranks=long,candidates=cfg$candidates)
}

# 05. Configuration search
mixed_distance <- function(a,b,cfg) {
  vars<-cfg$candidates;dist<-matrix(0,nrow(a),nrow(b))
  for(v in vars) {
    if(v%in%cfg$categorical)dist<-dist+outer(as.character(a[[v]]),as.character(b[[v]]),"!=")
    else {rng<-diff(range(c(a[[v]],b[[v]])));if(rng>0)dist<-dist+abs(outer(a[[v]],b[[v]],"-"))/rng}
  }
  dist/length(vars)
}
balance_training <- function(data,cfg,method,seed) {
  assert(method%in%cfg$balance_methods,"Unknown imbalance method");set_seed(seed)
  counts<-table(factor(data$y,levels=0:1));minor<-as.integer(names(counts)[which.min(counts)])
  ix_min<-which(data$y==minor);ix_maj<-which(data$y!=minor)
  needed<-max(0L,length(ix_maj)-length(ix_min));out<-data;generated<-0L;removed<-0L;actual<-method;note<-""
  if(method!="None"&&needed>0) {
    if(method=="ROS"||length(ix_min)<2L) {
      if(method!="ROS"){actual<-"ROS";note<-"Fewer than two minority subjects; training-only ROS fallback"}
      chosen<-ix_min[sample.int(length(ix_min),needed,replace=TRUE)];extra<-data[chosen,,drop=FALSE]
    } else {
      small<-data[ix_min,,drop=FALSE];dm<-mixed_distance(small,small,cfg);diag(dm)<-Inf
      kk<-min(cfg$synthetic_k,nrow(small)-1L)
      nn<-lapply(seq_len(nrow(small)),function(i)order(dm[i,],seq_len(ncol(dm)))[seq_len(kk)])
      weights<-rep(1,nrow(small))
      if(method=="ADASYN") {
        da<-mixed_distance(small,data,cfg);da[cbind(seq_len(nrow(small)),ix_min)]<-Inf
        ka<-min(cfg$synthetic_k,nrow(data)-1L)
        weights<-vapply(seq_len(nrow(small)),function(i)mean(data$y[order(da[i,],seq_len(ncol(da)))[seq_len(ka)]]!=minor),numeric(1))
        if(sum(weights)==0){weights[]<-1;note<-"ADASYN has no majority neighbours; uniform SMOTE allocation"}
      }
      base<-sample.int(nrow(small),needed,replace=TRUE,prob=weights);extra<-small[base,,drop=FALSE]
      neighbour<-integer(needed);fraction<-numeric(needed)
      pick_base<-matrix(FALSE,needed,length(cfg$categorical))
      for(j in seq_len(needed)) {
        candidates<-nn[[base[j]]]
        neighbour[j]<-candidates[sample.int(length(candidates),1L)]
        fraction[j]<-runif(1)
        pick_base[j,]<-runif(length(cfg$categorical))<.5
      }
      for(v in cfg$candidates){
        if(v%in%cfg$categorical){
          take<-ifelse(pick_base[,match(v,cfg$categorical)],base,neighbour)
          extra[[v]]<-small[[v]][take]
        } else extra[[v]]<-small[[v]][base]+fraction*(small[[v]][neighbour]-small[[v]][base])
      }
      # Synthetic rows are training devices. They do not become real patients or
      # change cohort counts. The observed-study eligibility definition is audited.
      if(all(c("MMEF_pp","MEF50_pp","MEF25_pp")%in%names(extra))) {
        fail<-which(rowSums(extra[c("MMEF_pp","MEF50_pp","MEF25_pp")]<65)<2L)
        if(length(fail)) {

          # Replace only invalid synthetic interpolations by their minority seed.
          extra[fail,cfg$candidates]<-small[base[fail],cfg$candidates,drop=FALSE]
          note<-paste(note,paste(length(fail),"synthetic interpolations outside SAD support replaced by their seed"),sep="; ")
        }
      }
    }
    extra$key<-paste0("synthetic_",method,"_",seed,"_",seq_len(needed));extra$id<-extra$key
    out<-rbind(data,extra);rownames(out)<-NULL;generated<-needed
    if(method=="SMOTE_Tomek") {
      nearest<-integer(nrow(out))
      for(start in seq.int(1L,nrow(out),by=192L)){
        rows<-start:min(nrow(out),start+191L)
        dd<-mixed_distance(out[rows,,drop=FALSE],out,cfg)
        dd[cbind(seq_along(rows),rows)]<-Inf
        nearest[rows]<-max.col(-dd,ties.method="first")
      }
      mutual<-nearest[nearest]==seq_len(nrow(out))&out$y!=out$y[nearest]
      remove<-which(mutual&out$y!=minor);removed<-length(remove)
      if(removed)out<-out[-remove,,drop=FALSE]
    }
  }
  assert(all(out$y%in%0:1)&&length(unique(out$y))==2L,"Resampling lost an outcome class")
  for(v in cfg$categorical)assert(all(as.character(out[[v]])%in%levels(data[[v]])),"Synthetic nominal category is invalid")
  list(data=out,audit=data.frame(method=method,actual_method=actual,original_n=nrow(data),original_events=sum(data$y),
    resampled_n=nrow(out),resampled_events=sum(out$y),synthetic_or_duplicate_rows=generated,
    tomek_majority_removed=removed,seed=seed,note=trimws(note),stringsAsFactors=FALSE))
}
bin_labels <- function(cuts) {
  fmt<-function(x)format(signif(x,10),trim=TRUE,scientific=FALSE)
  if(!length(cuts))return("All values")
  c(paste0("<= ",fmt(cuts[1])),if(length(cuts)>1L)paste0("(",fmt(head(cuts,-1)),", ",fmt(tail(cuts,-1)),"]"),paste0("> ",fmt(tail(cuts,1))))
}
make_spec <- function(cuts) {
  cuts<-sort(unique(signif(cuts,12L)));list(kind="numeric",cuts=cuts,levels=paste0("b",seq_len(length(cuts)+1L)),labels=bin_labels(cuts))
}
apply_bin <- function(x,spec) {
  if(spec$kind=="factor") {
    z<-as.character(x);assert(all(z%in%spec$levels),"Unseen categorical predictor")
  } else {
    assert(all(is.finite(x)),"Nonfinite score input after training-only imputation")
    z<-paste0("b",as.integer(cut(x,c(-Inf,spec$cuts,Inf),right=TRUE,include.lowest=TRUE)))
  }
  factor(z,levels=spec$levels)
}
learn_bin <- function(x,y,variable,recipe,cfg) {
  if(variable%in%cfg$categorical)return(list(kind="factor",levels=levels(x),labels=levels(x)))
  probs<-if(recipe=="quartile")c(.25,.5,.75)else c(.05,.20,.80,.95)
  cuts<-as.numeric(quantile(x,probs,na.rm=FALSE,type=8))
  if(recipe=="rounded")cuts<-round(cuts,if(variable=="FEV1_FVC")2L else if(variable=="BMI")1L else 0L)
  cuts<-sort(unique(signif(cuts[cuts>=min(x)&cuts<max(x)],12L)))
  repeat {
    sp<-make_spec(cuts);z<-as.integer(apply_bin(x,sp));n<-tabulate(z,length(sp$levels));events<-tabulate(z[y==1],length(sp$levels))
    bad<-which(n<cfg$min_bin_n|events<cfg$min_bin_events|n-events<cfg$min_bin_events)
    if(!length(bad)||!length(cuts))break
    j<-bad[which.min(n[bad])]
    if(j==1L)remove<-1L else if(j==length(n))remove<-length(cuts) else {
      rates<-(events+.5)/(n+1);remove<-if(abs(rates[j]-rates[j-1])<=abs(rates[j]-rates[j+1]))j-1L else j}
    cuts<-cuts[-remove]
  }
  make_spec(cuts)
}
make_score_tables <- function(tab) {
  positive<-tab$contribution[tab$contribution>1e-8]
  assert(length(positive)>0L,"No positive score contribution")
  tab$raw_points<-round(pmax(tab$contribution,0)/min(positive))
  mx<-tapply(tab$raw_points,tab$variable,max);raw_max<-sum(mx)
  assert(is.finite(raw_max)&&raw_max>0,"Invalid original integer score maximum")
  tab$exact_percent_points<-100*tab$raw_points/raw_max
  # Largest-remainder allocation makes the sum of variable maxima exactly 100.
  budgets<-100*mx/raw_max;allocation<-floor(budgets);left<-as.integer(100-sum(allocation))
  if(left>0L){ix<-order(-(budgets-allocation),names(allocation))[seq_len(left)];allocation[ix]<-allocation[ix]+1L}
  tab$points<-0L
  for(v in names(mx)){ii<-which(tab$variable==v);if(mx[v]>0)tab$points[ii]<-as.integer(round(tab$raw_points[ii]/mx[v]*allocation[v]))}
  assert(sum(tapply(tab$points,tab$variable,max))==100,"Final score maxima do not sum to 100")
  tab
}
score_values <- function(model,data,kind=c("percent","raw","linear")) {
  kind<-match.arg(kind);column<-if(kind=="percent")"points"else "raw_points";out<-numeric(nrow(data))
  for(v in model$variables){z<-as.character(apply_bin(data[[v]],model$bins[[v]]));t<-model$score_table[model$score_table$variable==v,]
    pts<-t[[column]][match(z,t$level)];assert(all(is.finite(pts)),paste("Unmapped score bin:",v));out<-out+pts}
  if(kind=="linear")out<-100*out/model$raw_max
  out
}
fit_score <- function(train_imputed,variables,recipe,balance,cfg,seed,resampled=NULL) {
  d<-train_imputed;bins<-setNames(lapply(variables,function(v)learn_bin(d[[v]],d$y,v,recipe,cfg)),variables)
  rr<-if(is.null(resampled))balance_training(d,cfg,balance,seed)else resampled
  train<-rr$data
  active<-variables[vapply(variables,function(v)length(unique(as.character(apply_bin(train[[v]],bins[[v]]))))>1L,logical(1))]
  fitdata<-data.frame(y=train$y)
  for(v in active)fitdata[[v]]<-apply_bin(train[[v]],bins[[v]])
  form<-if(length(active))reformulate(active,response="y")else y~1
  fit<-fit_logit(form,fitdata)
  baseline<-fitdata[1,active,drop=FALSE]
  for(v in active)baseline[[v]]<-factor(bins[[v]]$levels[1],levels=bins[[v]]$levels)
  table_rows<-lapply(variables,function(v){sp<-bins[[v]]
    contribution<-rep(0,length(sp$levels))
    if(v%in%active){nd<-baseline[rep(1,length(sp$levels)),,drop=FALSE];nd[[v]]<-factor(sp$levels,levels=sp$levels)
      lp<-predict_logit(fit,nd,type="link");contribution<-pmax(lp-min(lp),0)}
    z<-as.integer(apply_bin(d[[v]],sp));data.frame(variable=v,level=sp$levels,interval=sp$labels,contribution=contribution,
      n=tabulate(z,length(sp$levels)),events=tabulate(z[d$y==1],length(sp$levels)),stringsAsFactors=FALSE)})
  tab<-make_score_tables(bind_rows(table_rows));raw_max<-sum(tapply(tab$raw_points,tab$variable,max))
  model<-list(variables=variables,bins=bins,score_table=tab,raw_max=unname(raw_max),recipe=recipe,balance=balance,
    effective_k=sum(tapply(tab$points,tab$variable,max)>0),requested_k=length(variables))
  sr<-score_values(model,d,"raw");sp<-score_values(model,d,"percent")
  raw_fit<-fit_logit(y~score,data.frame(y=d$y,score=sr))
  pct_fit<-fit_logit(y~score,data.frame(y=d$y,score=sp))
  model$raw_mapping<-setNames(unname(raw_fit$coefficients[c("(Intercept)","score")]),c("intercept","slope"))
  model$percent_mapping<-setNames(unname(pct_fit$coefficients[c("(Intercept)","score")]),c("intercept","slope"))
  assert(model$raw_mapping["slope"]>0&&model$percent_mapping["slope"]>0,"Diagnostic mapping is not increasing")
  model$exact_linear_mapping<-c(intercept=unname(model$raw_mapping[1]),slope=unname(model$raw_mapping[2]*raw_max/100))
  model$fit_diagnostics<-data.frame(component=c("binned_logistic","raw_diagnostic_fit","integer_diagnostic_fit"),
    method=c(fit$method,raw_fit$method,pct_fit$method),diagnostic=c(fit$diagnostic,raw_fit$diagnostic,pct_fit$diagnostic),stringsAsFactors=FALSE)
  model$resampling_audit<-rr$audit
  model
}
score_fitted_value <- function(model,score,kind="percent") {
  b<-if(kind=="raw")model$raw_mapping else if(kind=="linear")model$exact_linear_mapping else model$percent_mapping
  plogis(b[1]+b[2]*score)
}
model_grid <- function(cfg) {
  g<-expand.grid(k=cfg$candidate_k,recipe=cfg$recipes,balance=cfg$balance_methods,stringsAsFactors=FALSE)
  g$id<-sprintf("c%03d",seq_len(nrow(g)));g
}

select_configuration <- function(summary,cfg) {
  # Apply the AUC tolerance to candidate models within the selected size policy.

  required<-c("id","k","recipe","balance","eligible","AUC","Brier")
  assert(all(required%in%names(summary)),"Candidate summary is incomplete")
  good<-summary[summary$eligible & is.finite(summary$AUC) & is.finite(summary$Brier),,drop=FALSE]
  assert(nrow(good)>0L,"No configuration completed all inner folds")
  policy<-cfg$selection_policy
  assert(policy%in%c("fixed_k","auc_tolerance"),"Unknown model-size policy")
  pool<-if(policy=="fixed_k")good[good$k==cfg$fixed_k,,drop=FALSE]else good
  assert(nrow(pool)>0L,paste("No valid model in the requested size budget K=",cfg$fixed_k,
    "; no silent fallback to a larger model is allowed"))
  best_global<-max(good$AUC);best_pool<-max(pool$AUC)
  short<-pool[pool$AUC>=best_pool-cfg$auc_tolerance-1e-12,,drop=FALSE]
  short<-short[order(short$k,short$Brier,-short$AUC,short$balance!="None",
    match(short$recipe,cfg$recipes),short$id),,drop=FALSE]
  selected<-short[1,,drop=FALSE]
  selected$selection_policy<-policy
  selected$selection_fixed_k<-if(policy=="fixed_k")cfg$fixed_k else NA_integer_
  selected$global_best_auc<-best_global
  selected$budget_best_auc<-best_pool
  selected$auc_tolerance_within_budget<-cfg$auc_tolerance
  selected$auc_loss_vs_global_best<-best_global-selected$AUC
  selected$selection_reason<-if(policy=="fixed_k")
    "Within-size selection using AUC tolerance and Brier score" else
    "Smallest K within global AUC tolerance, then lowest Brier"
  audit<-summary
  audit$within_size_budget<-if(policy=="fixed_k")audit$k==cfg$fixed_k else TRUE
  audit$within_auc_band<-audit$eligible & is.finite(audit$AUC) &
    audit$within_size_budget & audit$AUC>=best_pool-cfg$auc_tolerance-1e-12
  audit$selected<-audit$id==selected$id
  audit$selection_policy<-policy
  list(selected=selected,audit=audit)
}
search_models <- function(data,cfg,seed,label) {
  grid<-model_grid(cfg);key<-hash_object(list(cfg$signature,data,seed,grid,"search"))
  saved<-checkpoint_get(cfg,paste0(label,"_search_complete"),key);if(!is.null(saved))return(saved)
  records<-predictions<-diagnostics<-resampling<-fold_tables<-list()
  for(r in seq_len(cfg$inner_repeats)) {
    ff<-stratified_folds(data$y,cfg$inner_folds,seed+r*10000L)
    fold_tables[[r]]<-data.frame(repeat_id=r,fold=ff,row_index=seq_len(nrow(data)))
    for(f in seq_len(cfg$inner_folds)) {
      cp<-paste0(label,"_inner_",r,"_",f);part<-checkpoint_get(cfg,cp,key)
      if(is.null(part)) {
        tr0<-data[ff!=f,,drop=FALSE];va0<-data[ff==f,,drop=FALSE]
        assert(!any(tr0$key%in%va0$key),"Inner training and validation overlap")
        prep<-fit_preprocessor(tr0,cfg);tr<-apply_preprocessor(tr0,prep);va<-apply_preprocessor(va0,prep)
        ranking_seed<-seed+r*10000L+f*100L
        ranking<-rank_all(tr0,cfg,ranking_seed)
        balances<-setNames(lapply(seq_along(cfg$balance_methods),function(j)
          tryCatch(balance_training(tr,cfg,cfg$balance_methods[j],ranking_seed+10L+j),error=function(e)e)),cfg$balance_methods)
        rr<-pr<-dg<-rs<-list()
        for(j in seq_along(balances))if(!inherits(balances[[j]],"error"))
          rs[[j]]<-cbind(repeat_id=r,fold=f,balances[[j]]$audit)
        for(i in seq_len(nrow(grid))) {
          g<-grid[i,,drop=FALSE];vars<-head(ranking$variable,g$k)
          bdata<-balances[[g$balance]]
          fit<-if(inherits(bdata,"error"))bdata else tryCatch(
            fit_score(tr,vars,g$recipe,g$balance,cfg,ranking_seed,resampled=bdata),error=function(e)e)
          good<-!inherits(fit,"error");pa<-pb<-NA_real_;eff<-NA_integer_;reason<-""
          if(good) {
            pp<-score_fitted_value(fit,score_values(fit,va,"percent"))
            pa<-auc_rank(va$y,pp);pb<-mean((va$y-pp)^2);eff<-fit$effective_k
            assert(all(is.finite(pp)),"Nonfinite candidate validation prediction")
            pr[[length(pr)+1L]]<-data.frame(id=g$id,row_index=which(ff==f),repeat_id=r,fold=f,probability=pp)
            fd<-fit$fit_diagnostics;fd<-fd[fd$method!="MLE"|nzchar(fd$diagnostic),,drop=FALSE]
            if(nrow(fd))dg[[length(dg)+1L]]<-cbind(id=g$id,repeat_id=r,fold=f,fd)
          } else reason<-conditionMessage(fit)
          rr[[i]]<-cbind(g,data.frame(repeat_id=r,fold=f,valid_n=nrow(va),valid_events=sum(va$y),
            AUC=pa,Brier=pb,effective_k=eff,status=if(good)"ok"else"failed",reason=reason,variables=paste(vars,collapse=";")))
        }
        part<-list(records=bind_rows(rr),predictions=bind_rows(pr),diagnostics=bind_rows(dg),resampling=bind_rows(rs),ranking=ranking)
        checkpoint_put(part,cfg,cp,key)
      }
      records[[length(records)+1L]]<-part$records;predictions[[length(predictions)+1L]]<-part$predictions
      diagnostics[[length(diagnostics)+1L]]<-part$diagnostics;resampling[[length(resampling)+1L]]<-part$resampling
      cat(label,": inner repeat",r,"/",cfg$inner_repeats,"fold",f,"/",cfg$inner_folds,
          "; valid configs",sum(part$records$status=="ok"),"/",nrow(grid),"\n");flush.console()
    }
  }
  rec<-bind_rows(records);pred<-bind_rows(predictions);summaries<-repeat_metrics<-list()
  total<-cfg$inner_folds*cfg$inner_repeats
  for(i in seq_len(nrow(grid))) {
    g<-grid[i,,drop=FALSE];z<-rec[rec$id==g$id,];complete<-nrow(z)==total&&all(z$status=="ok")
    aucs<-briers<-numeric()
    if(complete)for(r in seq_len(cfg$inner_repeats)) {
      pp<-pred[pred$id==g$id&pred$repeat_id==r,];pp<-pp[order(pp$row_index),]
      assert(identical(as.integer(pp$row_index),seq_len(nrow(data))),"Candidate OOF coverage is incomplete or duplicated")
      aucs[r]<-auc_rank(data$y,pp$probability);briers[r]<-mean((data$y-pp$probability)^2)
      repeat_metrics[[length(repeat_metrics)+1L]]<-data.frame(id=g$id,repeat_id=r,AUC=aucs[r],Brier=briers[r])
    }
    summaries[[i]]<-cbind(g,data.frame(AUC=if(complete)mean(aucs)else NA_real_,Brier=if(complete)mean(briers)else NA_real_,
      lower=if(complete)min(aucs)else NA_real_,upper=if(complete)max(aucs)else NA_real_,
      valid_folds=sum(z$status=="ok"),total_folds=total,
      effective_k_min=if(any(z$status=="ok"))min(z$effective_k[z$status=="ok"])else NA_integer_,
      effective_k_max=if(any(z$status=="ok"))max(z$effective_k[z$status=="ok"])else NA_integer_,
      eligible=complete&&all(is.finite(c(aucs,briers))),reason=if(complete)""else paste(unique(z$reason[z$status!="ok"]),collapse="; ")))
  }
  summary<-bind_rows(summaries)
  selection<-select_configuration(summary,cfg);selected<-selection$selected
  per_k<-function(reference=FALSE)bind_rows(lapply(cfg$candidate_k,function(k){
    z<-summary[summary$k==k,];if(reference)z<-z[z$recipe=="quantile"&z$balance=="None",]
    ok<-z[z$eligible,];if(nrow(ok)){ok<-ok[order(-ok$AUC,ok$Brier,ok$balance!="None",ok$id),];row<-ok[1,,drop=FALSE];row$status<-"estimable"}
    else {row<-z[1,,drop=FALSE];row$status<-"not_estimable"}
    row
  }))
  ranking<-rank_all(data,cfg,seed+990000L)
  out<-list(selected=selected,summary=summary,selection_audit=selection$audit,
    parsimony=per_k(FALSE),reference_parsimony=per_k(TRUE),
    fold_results=rec,folds=bind_rows(fold_tables),ranking=ranking,seed=seed,label=label,
    repeat_metrics=bind_rows(repeat_metrics),diagnostics=bind_rows(diagnostics),resampling=bind_rows(resampling))
  checkpoint_put(out,cfg,paste0(label,"_search_complete"),key)
  out
}
step05_main <- function(cfg) {
  input<-read_state(cfg,"02");read_state(cfg,"04")
  search<-search_models(input$cohorts$development,cfg,cfg$seed+50000L,"development")
  assert(setequal(search$parsimony$k,cfg$candidate_k),"The parsimony table omits requested predictor counts")
  csv_out(search$summary,cfg,"development_candidate_summary")
  csv_out(search$fold_results,cfg,"development_candidate_fold_audit")
  csv_out(search$parsimony,cfg,"full_parsimony_tuned")
  csv_out(search$reference_parsimony,cfg,"full_parsimony_None_quantile")
  csv_out(search$repeat_metrics,cfg,"candidate_repeat_metrics")
  csv_out(search$diagnostics,cfg,"development_numerical_fallbacks")
  csv_out(search$resampling,cfg,"development_resampling_audit")
  csv_out(search$selected,cfg,"selected_development_configuration")
  csv_out(search$selection_audit,cfg,"development_selection_policy_audit")
  csv_out(search$ranking,cfg,"final_development_variable_order")
  print(search$parsimony[c("k","recipe","balance","AUC","Brier","status")],row.names=FALSE)
  cat("Selected configuration:\n");print(search$selected,row.names=FALSE)
  search
}

# 06. Scoring and estimation
fit_model_set <- function(data,variables,selected,cfg,seed) {
  prep<-fit_preprocessor(data,cfg);d<-apply_preprocessor(data,prep)
  sm<-fit_score(d,variables,selected$recipe,selected$balance,cfg,seed)
  lr1<-fit_logit(y~FEV1_FVC,d);lr2<-fit_logit(reformulate(variables,response="y"),d)
  list(score_model=sm,LR1=lr1,LR2=lr2,preprocess=prep,variables=variables,
    fit_diagnostics=rbind(sm$fit_diagnostics,
      data.frame(component=c("LR1","LR2"),method=c(lr1$method,lr2$method),diagnostic=c(lr1$diagnostic,lr2$diagnostic))))
}
predict_model_set <- function(bundle,data,cohort=NULL) {
  d<-apply_preprocessor(data,bundle$preprocess);sm<-bundle$score_model
  raw<-score_values(sm,d,"raw");pct<-score_values(sm,d,"percent");linear<-100*raw/sm$raw_max
  p_raw<-score_fitted_value(sm,raw,"raw");p_pct<-score_fitted_value(sm,pct,"percent")
  prob<-list(AS=p_pct,AS_RAW=p_raw,AS_LINEAR=p_raw,LR1=predict_logit(bundle$LR1,d),LR2=predict_logit(bundle$LR2,d))
  scores<-list(AS=pct,AS_RAW=raw,AS_LINEAR=linear,LR1=rep(NA_real_,nrow(d)),LR2=rep(NA_real_,nrow(d)))
  bind_rows(lapply(names(prob),function(m)data.frame(key=d$key,id=d$id,cohort=if(is.null(cohort))d$cohort else cohort,
    y=as.integer(d$y),model=m,probability=as.numeric(prob[[m]]),score=scores[[m]],stringsAsFactors=FALSE)))
}
predict_bundle <- function(bundle,data,cohort=NULL) predict_model_set(bundle,data,cohort)

fit_bundle <- function(data,search,cfg,seed,label) {
  selected<-search$selected;vars<-head(search$ranking$variable,selected$k)
  assert(length(vars)==selected$k&&all(vars%in%cfg$candidates),"Selected final variable list is invalid")
  full<-fit_model_set(data,vars,selected,cfg,seed)
  full$selected<-selected;full$ranking<-search$ranking
  full$training_keys<-data$key;full$score_model$training_prevalence<-mean(data$y)
  full
}
step06_main <- function(cfg) {
  input<-read_state(cfg,"02");search<-read_state(cfg,"05");d<-input$cohorts$development
  bundle<-fit_bundle(d,search,cfg,cfg$seed+6000L,"development")
  pred<-predict_bundle(bundle,d)
  imputation_summary<-as12_imputation_audit(d,bundle$preprocess,cfg,"development_final")
  scope<-"Development apparent; fixed-prediction bootstrap and exploratory conditional DeLong inference; selection optimism not removed"
  perf<-evaluate_predictions(pred,cfg,cfg$seed+6100L,scope)
  cmp<-paired_comparisons(pred,cfg,cfg$seed+6200L,scope=scope)
  sc<-score_comparisons(pred,cfg,cfg$seed+6300L,scope=scope)
  csv_out(bundle$score_model$score_table,cfg,"score_table_original_exact100_integer100")
  csv_out(bundle$fit_diagnostics,cfg,"final_model_fit_diagnostics")
  csv_out(perf,cfg,"development_performance")
  csv_out(cmp,cfg,"development_model_comparisons");csv_out(sc,cfg,"development_score_transformation_comparisons")
  csv_out(pred,cfg,"development_predictions",private=TRUE)
  specification<-list(variables=bundle$variables,configuration=bundle$selected,bins=bundle$score_model$bins,
    original_max=bundle$score_model$raw_max,points=bundle$score_model$score_table[c("variable","level","points")],
    use="Ordinal ranking only. The integer total has no time unit and is not a percentage or a risk ratio.")
  jsonlite::write_json(specification,file.path(cfg$output_dir,"tables","frozen_model_specification.json"),pretty=TRUE,auto_unbox=TRUE,digits=16)
  cat("Final variables:",paste(bundle$variables,collapse=", "),"\n")
  cat("Requested K:",length(bundle$variables),"; nonzero integer-point variables:",bundle$score_model$effective_k,"\n")
  list(bundle=bundle,imputation_summary=imputation_summary,predictions=pred,performance=perf,
    comparisons=cmp,score_comparisons=sc,score_table=bundle$score_model$score_table)
}

# 07. Outer validation
validate_prediction_frame <- function(pred, allow_repeats = FALSE) {
  required <- c("key", "cohort", "y", "model", "probability")
  assert(is.data.frame(pred) && nrow(pred) > 0L && all(required %in% names(pred)),
         "Prediction data are empty or missing required columns")
  assert(!anyNA(pred$key) && all(nzchar(as.character(pred$key))), "Prediction keys are missing")
  assert(!anyNA(pred$cohort) && !anyNA(pred$model), "Prediction cohort/model is missing")
  assert(all(!is.na(pred$y) & pred$y %in% 0:1), "Evaluation outcome must be observed binary 0/1")
  assert(all(is.finite(pred$probability) & pred$probability >= 0 & pred$probability <= 1),
         "Evaluation probabilities must be finite and in [0,1]")
  grouping <- c("cohort", "model", "key")
  if (allow_repeats) {
    assert("repeat_id" %in% names(pred) && !anyNA(pred$repeat_id), "Repeated predictions lack repeat_id")
    grouping <- c(grouping, "repeat_id")
  }
  assert(!anyDuplicated(pred[grouping]), "Duplicate subject predictions within an inferential model/cohort")
  invisible(TRUE)
}

annotate_outer_audit <- function(x, repeat_id, fold) {
  if (is.null(x) || !is.data.frame(x) || !nrow(x)) return(data.frame())
  if ("repeat_id" %in% names(x)) names(x)[names(x) == "repeat_id"] <- "inner_repeat_id"
  x$repeat_id <- as.integer(repeat_id)
  x$outer_fold <- as.integer(fold)
  x
}

nested_outer_fit <- function(data, folds, repeat_id, fold, cfg, seed, label) {
  fit_seed <- as.integer(seed + repeat_id * 100000L + fold * 1000L)
  task_label <- sprintf("%s_outer_r%02d_f%02d", label, repeat_id, fold)
  key <- hash_object(list(signature = cfg$signature, data = data, folds = folds,
                          repeat_id = repeat_id, fold = fold, seed = fit_seed, label = task_label))
  old <- checkpoint_get(cfg, task_label, key)
  if (!is.null(old)) {
    validate_prediction_frame(old$predictions)
    cat(task_label, "resumed validated checkpoint\n"); flush.console()
    return(old)
  }
  train <- data[folds != fold, , drop = FALSE]
  valid <- data[folds == fold, , drop = FALSE]
  assert(nrow(train) > 0L && nrow(valid) > 0L, "Empty outer training or validation fold")
  assert(!any(train$key %in% valid$key), "Outer training and validation subjects overlap")
  cat(task_label, "search started; training n =", nrow(train), "; held-out n =", nrow(valid), "\n")
  flush.console()
  search <- search_models(train, cfg, seed = fit_seed + 1L, label = task_label)
  bundle <- fit_bundle(train, search, cfg, seed = fit_seed + 2L, label = task_label)
  pred <- predict_bundle(bundle, valid, cohort = "internal_oof")
  pred$repeat_id <- as.integer(repeat_id)
  pred$fold <- as.integer(fold)
  pred$outer_fit_seed <- fit_seed
  validate_prediction_frame(pred)
  assert(setequal(pred$key, valid$key), "Outer predictions do not cover precisely the held-out subjects")
  selection <- search$selected
  selection$repeat_id <- as.integer(repeat_id)
  selection$fold <- as.integer(fold)
  selection$variables <- paste(bundle$variables, collapse = ";")
  selection$training_n <- nrow(train)
  selection$training_events <- sum(train$y)
  selection$validation_n <- nrow(valid)
  selection$validation_events <- sum(valid$y)
  selection$fit_seed <- fit_seed
  annotate <- function(x) annotate_outer_audit(x, repeat_id, fold)
  out <- list(predictions = pred, selection = selection,
              search_summary = annotate(search$summary),
              search_fold_results = annotate(search$fold_results),
              search_diagnostics = annotate(search$diagnostics),
              resampling_audit = annotate(search$resampling),
              training_keys = train$key, validation_keys = valid$key,
              fit_diagnostics = bundle$fit_diagnostics, score_table = bundle$score_model$score_table)
  checkpoint_put(out, cfg, task_label, key)
  cat(task_label, "complete\n"); flush.console()
  out
}

nested_validation <- function(data, cfg, seed, label = "primary") {
  assert(nrow(data) > 1L && !anyDuplicated(data$key), "Development keys must be unique")
  assert(all(!is.na(data$y) & data$y %in% 0:1), "Nested validation needs observed binary outcomes")
  assert(cfg$outer_folds >= 2L && cfg$outer_repeats >= 1L, "Invalid nested CV settings")
  outputs <- list(); assignments <- list(); counter <- 0L
  for (r in seq_len(cfg$outer_repeats)) {
    fold_seed <- as.integer(seed + r * 101L)
    folds <- stratified_folds(data$y, cfg$outer_folds, fold_seed)
    assert(setequal(folds, seq_len(cfg$outer_folds)), "Outer fold assignment has incomplete coverage")
    assignments[[r]] <- data.frame(key = data$key, id = data$id, cohort = "development",
      row_index = seq_len(nrow(data)), repeat_id = r, fold = folds, fold_seed = fold_seed)
    for (f in seq_len(cfg$outer_folds)) {
      counter <- counter + 1L
      outputs[[counter]] <- nested_outer_fit(data, folds, r, f, cfg, seed, label)
    }
  }
  pred <- bind_rows(lapply(outputs, `[[`, "predictions"))
  validate_prediction_frame(pred, allow_repeats = TRUE)
  models <- c("AS", "AS_RAW", "AS_LINEAR", "LR1", "LR2")
  assert(nrow(pred) == nrow(data) * length(models) * cfg$outer_repeats,
         "Missing repeated nested predictions")
  for (r in seq_len(cfg$outer_repeats)) for (m in models) {
    p <- pred[pred$repeat_id == r & pred$model == m, , drop = FALSE]
    assert(nrow(p) == nrow(data) && setequal(p$key, data$key),
           "Each nested repeat/model must predict every development subject once")
  }
  primary <- pred[pred$repeat_id == 1L, , drop = FALSE]
  scope <- paste("Repeated nested CV: repeat 1; fixed-OOF subject-bootstrap intervals;",
                 "exploratory conditional-on-predictions P values; not full algorithm uncertainty")
  performance <- evaluate_predictions(primary, cfg, seed + 71001L, scope = scope)
  comparisons <- paired_comparisons(primary, cfg, seed + 71003L, scope = scope)
  score_comparison <- score_comparisons(primary, cfg, seed + 71004L, scope = scope)
  repeat_metrics <- bind_rows(lapply(split(pred, interaction(pred$repeat_id, pred$model, drop = TRUE)), function(d) {
    values <- metric_vector(d$y, d$probability)
    data.frame(cohort = "internal_oof", repeat_id = d$repeat_id[1], model = d$model[1],
      metric = names(values), estimate = unname(values), n = nrow(d), events = sum(d$y),
      scope = "Descriptive repeated-CV stability; repeats not pooled as independent subjects")
  }))
  list(predictions = pred, primary_predictions = primary, performance = performance,
       comparisons = comparisons,
       score_comparisons = score_comparison, repeat_metrics = repeat_metrics,
       selections = bind_rows(lapply(outputs, `[[`, "selection")),
       fold_points = bind_rows(lapply(outputs,function(x)cbind(repeat_id=x$selection$repeat_id,fold=x$selection$fold,config=x$selection$id,x$score_table))),
       fold_assignments = bind_rows(assignments),
       search_summary = bind_rows(lapply(outputs, `[[`, "search_summary")),
       search_fold_results = bind_rows(lapply(outputs, `[[`, "search_fold_results")),
       search_diagnostics = bind_rows(lapply(outputs, `[[`, "search_diagnostics")),
       resampling_audit = bind_rows(lapply(outputs, `[[`, "resampling_audit")),
       fit_diagnostics = lapply(outputs, `[[`, "fit_diagnostics"), scope = scope)
}

step07_main <- function(cfg) {
  input <- read_state(cfg, "02")
  read_state(cfg, "06")
  out <- nested_validation(input$cohorts$development, cfg, cfg$seed + 700000L, "primary")
  for (nm in c("performance", "comparisons", "score_comparisons",
               "repeat_metrics", "selections", "fold_points", "search_summary", "search_fold_results",
               "search_diagnostics", "resampling_audit"))
    csv_out(out[[nm]], cfg, paste0("nested_", nm))
  csv_out(out$predictions, cfg, "nested_oof_predictions", private = TRUE)
  csv_out(out$fold_assignments, cfg, "outer_fold_assignments", private = TRUE)
  out
}

# 08. Community validation
step08_main <- function(cfg) {
  input <- read_state(cfg, "02")
  final <- read_state(cfg, "06")
  read_state(cfg, "07")
  pred <- predict_bundle(final$bundle, input$cohorts$community, cohort = "community")
  validate_prediction_frame(pred)
  scope <- paste("Community external validation of frozen development models;",
                 "subject-bootstrap intervals and paired DeLong AUC tests")
  out <- list(imputation_summary=as12_imputation_audit(input$cohorts$community,final$bundle$preprocess,cfg,"community_external"),
    predictions = pred,
    performance = evaluate_predictions(pred, cfg, cfg$seed + 80001L, scope = scope),
    comparisons = paired_comparisons(pred, cfg, cfg$seed + 80003L, scope = scope),
    score_comparisons = score_comparisons(pred, cfg, cfg$seed + 80004L, scope = scope),
    scope = scope)
  for (nm in c("performance", "comparisons", "score_comparisons"))
    csv_out(out[[nm]], cfg, paste0("community_", nm))
  csv_out(pred, cfg, "community_predictions", private = TRUE)
  out
}

# 09. Hospital evaluation
transport_logit <- function(p) {
  assert(all(is.finite(p) & p >= 0 & p <= 1), "Fitted values must be finite and in [0,1]")
  qlogis(pmax(.Machine$double.eps, pmin(1 - .Machine$double.eps, p)))
}

curve_bootstrap_bounds <- function(values, cfg) {
  values <- as.matrix(values)
  valid <- rowSums(is.finite(values))
  enough <- valid >= ceiling(cfg$bootstrap * cfg$min_ci_fraction)
  ci <- matrix(NA_real_, nrow(values), 2L)
  for (i in which(enough))
    ci[i, ] <- stats::quantile(values[i, is.finite(values[i, ])], c(.025, .975), names = FALSE)
  data.frame(lower = ci[, 1], upper = ci[, 2], bootstrap_valid = valid,
             bootstrap_requested = cfg$bootstrap, interval_ok = enough)
}

calibration_curve <- function(d, cfg, seed) {
  validate_prediction_frame(d)
  assert(length(unique(d$model)) == 1L && length(unique(d$cohort)) == 1L,
         "A calibration curve takes one cohort/model at a time")
  assert(cfg$bootstrap >= 1L, "Calibration requires at least one bootstrap resample")
  p <- d$probability; y <- d$y; n <- nrow(d)
  cuts <- unique(as.numeric(stats::quantile(p, seq(0, 1, .1), type = 8, names = FALSE)))
  internal <- if (length(cuts) > 2L) cuts[-c(1L, length(cuts))] else numeric()
  groups <- cut(p, c(-Inf, internal, Inf), include.lowest = TRUE)
  grouped <- bind_rows(lapply(split(seq_len(n), groups, drop = TRUE), function(ix) {
    ci <- stats::binom.test(sum(y[ix]), length(ix))$conf.int
    data.frame(probability = mean(p[ix]), observed = mean(y[ix]), lower = ci[1], upper = ci[2],
      kind = "group", n = length(ix), events = sum(y[ix]), bootstrap_valid = NA_integer_,
      bootstrap_requested = NA_integer_, interval_ok = TRUE,
      method = "Quantile calibration groups; exact binomial 95% CI",
      status = "ok", scope = "Calibration diagnostic groups, not clinical risk categories")
  }))
  grid <- if (length(unique(p)) > 1L) seq(min(p), max(p), length.out = 101L) else unique(p)
  lp <- transport_logit(p); grid_lp <- transport_logit(grid)
  unique_n <- length(unique(lp))
  basis_diagnostic <- ""
  smoother_basis <- if (unique_n >= 2L) "linear_logit" else "intercept"
  if (unique_n >= 2L) {
    x <- data.frame(lp = lp); grid_x <- data.frame(lp = grid_lp)
  } else {
    x <- data.frame(constant = rep(0, n)); grid_x <- data.frame(constant = rep(0, length(grid)))
  }
  if (unique_n >= 4L) {
    # Discrete scores can have enough distinct values but severely tied
    # quantiles, leaving automatic spline knots on a boundary. Guard basis
    # construction as well as fitting; the fixed-design bootstrap must use the
    # same declared estimator chosen here for the original prediction support.
    attempted <- tryCatch(withCallingHandlers({
      basis <- splines::ns(lp, df = 3L)
      bx <- as.data.frame(basis)
      gx <- as.data.frame(stats::predict(basis, newx = grid_lp))
      assert(all(is.finite(as.matrix(bx))) && all(is.finite(as.matrix(gx))) &&
               qr(cbind(1, as.matrix(bx)), tol = 1e-9)$rank == ncol(bx) + 1L,
             "Nonfinite or rank-deficient natural-spline calibration basis")
      list(x = bx, grid_x = gx)
    }, warning = function(w) stop(conditionMessage(w), call. = FALSE)), error = function(e) e)
    if (inherits(attempted, "error")) {
      basis_diagnostic <- paste("Natural-spline basis unavailable; linear-logit fallback:",
                                conditionMessage(attempted))
    } else {
      x <- attempted$x; grid_x <- attempted$grid_x; smoother_basis <- "natural_spline"
    }
  }
  names(x) <- names(grid_x) <- paste0("z", seq_len(ncol(x)))
  formula <- if (unique_n == 1L) stats::as.formula("y ~ 1") else
    stats::reformulate(names(x), response = "y")
  smooth_once <- function(ix) {
    if (length(unique(y[ix])) < 2L) return(rep(NA_real_, length(grid)))
    train <- data.frame(y = y[ix], x[ix, , drop = FALSE], check.names = FALSE)
    fit <- fit_logit(formula, train)
    as.numeric(predict_logit(fit, grid_x, type = "response"))
  }
  failure <- ""
  point <- tryCatch(smooth_once(seq_len(n)), error = function(e) {
    failure <<- conditionMessage(e); rep(NA_real_, length(grid))
  })
  set_seed(seed)
  boots <- matrix(NA_real_, nrow = length(grid), ncol = cfg$bootstrap)
  for (b in seq_len(cfg$bootstrap)) {
    ix <- sample.int(n, n, replace = TRUE)
    boots[, b] <- tryCatch(smooth_once(ix), error = function(e) rep(NA_real_, length(grid)))
  }
  ci <- curve_bootstrap_bounds(boots, cfg)
  if (!nzchar(failure) && any(!is.finite(point))) failure <- "Calibration smooth not estimable for this outcome/support"
  smooth <- data.frame(probability = grid, observed = point, lower = ci$lower, upper = ci$upper,
    kind = "smooth", n = n, events = sum(y), bootstrap_valid = ci$bootstrap_valid,
    bootstrap_requested = ci$bootstrap_requested, interval_ok = ci$interval_ok,
    method = paste(switch(smoother_basis,
      natural_spline = "Binomial natural-spline calibration (3 df)",
      linear_logit = "Binomial linear-logit calibration",
      intercept = "Binomial intercept-only calibration"), "; pointwise subject-bootstrap 95% CI"),
    basis = smoother_basis, basis_diagnostic = basis_diagnostic,
    status = if (nzchar(failure)) paste("unavailable:", failure) else
      if (nzchar(basis_diagnostic)) "ok; recorded linear-logit basis fallback" else "ok",
    scope = "Conditional on fixed predictions; smooth refitted in each subject resample")
  bind_rows(list(smooth, grouped))
}

calibration_summary <- function(d, cfg, seed, scope = "") {
  validate_prediction_frame(d)
  metric_names <- c("intercept", "slope", "O_E")
  get_values <- function(ix) {
    z <- calibration_stats(d$y[ix], d$probability[ix])
    as.numeric(z[metric_names])
  }
  point <- tryCatch(get_values(seq_len(nrow(d))), error = function(e) rep(NA_real_, 3L))
  set_seed(seed)
  boots <- matrix(NA_real_, 3L, cfg$bootstrap)
  for (b in seq_len(cfg$bootstrap)) {
    ix <- sample.int(nrow(d), nrow(d), replace = TRUE)
    boots[, b] <- tryCatch(get_values(ix), error = function(e) rep(NA_real_, 3L))
  }
  ci <- curve_bootstrap_bounds(boots, cfg)
  data.frame(cohort = d$cohort[1], model = d$model[1], metric = metric_names,
    estimate = point, lower = ci$lower, upper = ci$upper, n = nrow(d), events = sum(d$y),
    bootstrap_requested = cfg$bootstrap, bootstrap_valid = ci$bootstrap_valid,
    interval_ok = ci$interval_ok, scope = scope,
    status = ifelse(is.finite(point), "ok", "Calibration metric not estimable"))
}

fit_hospital_update <- function(y, lp, type) {
  assert(type %in% c("intercept", "intercept_slope"), "Unknown hospital update type")
  assert(length(y) == length(lp) && length(y) > 0L, "Invalid recalibration vectors")
  assert(all(!is.na(y) & y %in% 0:1) && all(is.finite(lp)), "Invalid recalibration outcome/logit")
  failed <- function(reason) list(intercept = NA_real_, slope = NA_real_, available = FALSE,
    method = "unavailable", diagnostic = reason, n = length(y), events = sum(y))
  if (length(unique(y)) < 2L) return(failed("Both outcome classes are required for hospital updating"))
  tryCatch({
    d <- data.frame(y = y, lp = lp)
    fit <- if (type == "intercept") fit_logit(y ~ 1, d, offset = lp) else fit_logit(y ~ lp, d)
    intercept <- unname(fit$coefficients["(Intercept)"])
    slope <- if (type == "intercept") 1 else unname(fit$coefficients["lp"])
    available <- length(intercept) == 1L && length(slope) == 1L &&
      is.finite(intercept) && is.finite(slope) && slope > 0
    diagnostic <- paste(fit$diagnostic, collapse = "; ")
    if (!available) diagnostic <- paste(diagnostic,
      "Nonfinite/nonpositive recalibration slope or coefficient: update unavailable; no clamping applied", sep = "; ")
    list(intercept = intercept, slope = slope, available = available,
         method = fit$method, diagnostic = diagnostic, n = length(y), events = sum(y))
  }, error = function(e) failed(conditionMessage(e)))
}

apply_recalibration_predictions <- function(d, coefficients, model) {
  validate_prediction_frame(d)
  assert(isTRUE(coefficients$available) && is.finite(coefficients$intercept) &&
           is.finite(coefficients$slope) && coefficients$slope > 0,
         "Only fitted finite positive-slope hospital updates may be applied")
  out <- d
  out$probability <- plogis(coefficients$intercept + coefficients$slope * transport_logit(d$probability))
  out$model <- model
  validate_prediction_frame(out)
  out
}

crossfit_hospital_updates <- function(hospital, cfg, seed) {
  validate_prediction_frame(hospital)
  assert(length(unique(hospital$model)) == 1L && all(hospital$cohort == "hospital"),
         "Transport updating requires hospital AS predictions only")
  assert(cfg$calibration_folds >= 2L && cfg$calibration_repeats >= 1L,
         "Invalid recalibration crossfit settings")
  lp <- transport_logit(hospital$probability)
  original <- hospital; original$model <- "AS_locked"; original$repeat_id <- 0L
  original$fold <- NA_integer_
  original$scope <- "Original hospital external validation of frozen development AS"
  parameters <- list(); apparent <- list(); crossfit <- list(); assignments <- list(); statuses <- list()
  parameter_row <- function(fit, type, repeat_id, fold, validation_n, scope) {
    data.frame(cohort = "hospital", type = type, repeat_id = repeat_id, fold = fold,
      intercept = fit$intercept, slope = fit$slope, available = fit$available,
      method = fit$method, diagnostic = fit$diagnostic, training_n = fit$n,
      training_events = fit$events, validation_n = validation_n, scope = scope,
      base_model_locked = TRUE)
  }
  for (type in c("intercept", "intercept_slope")) {
    fit <- fit_hospital_update(hospital$y, lp, type)
    par <- parameter_row(fit, type, 0L, 0L, nrow(hospital),
      "Full hospital sample. Apparent fit only. No independent validation.")
    par$model <- paste0("AS_", type, "_apparent")
    par$auc_change <- NA_real_
    if (isTRUE(fit$available)) {
      p <- apply_recalibration_predictions(hospital, fit, par$model)
      p$repeat_id <- 0L; p$fold <- NA_integer_; p$scope <- par$scope
      par$auc_change <- auc_rank(p$y, p$probability) - auc_rank(hospital$y, hospital$probability)
      apparent[[type]] <- p
    }
    parameters[[length(parameters) + 1L]] <- par
    statuses[[length(statuses) + 1L]] <- data.frame(model = par$model, repeat_id = 0L,
      available = fit$available, reason = fit$diagnostic, scope = par$scope)
  }
  for (r in seq_len(cfg$calibration_repeats)) {
    folds <- stratified_folds(hospital$y, cfg$calibration_folds, seed + r * 101L)
    assert(setequal(folds, seq_len(cfg$calibration_folds)), "Recalibration folds have incomplete coverage")
    assignments[[r]] <- data.frame(key = hospital$key, id = hospital$id, cohort = "hospital",
      repeat_id = r, fold = folds, seed = seed + r * 101L)
    for (type in c("intercept", "intercept_slope")) {
      scope <- paste("Hospital adaptation crossfit: base model locked; one held-out prediction per person;",
                     "not independent validation of final full-hospital coefficients")
      pieces <- list(); available <- TRUE; reasons <- character()
      for (f in seq_len(cfg$calibration_folds)) {
        train <- folds != f; held <- folds == f
        fit <- fit_hospital_update(hospital$y[train], lp[train], type)
        par <- parameter_row(fit, type, r, f, sum(held), scope)
        par$model <- paste0("AS_", type, "_crossfit")
        par$auc_change <- NA_real_
        parameters[[length(parameters) + 1L]] <- par
        if (!isTRUE(fit$available)) {
          available <- FALSE; reasons <- c(reasons, paste("fold", f, fit$diagnostic))
          next
        }
        p <- apply_recalibration_predictions(hospital[held, , drop = FALSE], fit, par$model)
        p$repeat_id <- r; p$fold <- f; p$scope <- scope
        pieces[[f]] <- p
      }
      if (available) {
        p <- bind_rows(pieces)
        p <- p[match(hospital$key, p$key), , drop = FALSE]
        assert(nrow(p) == nrow(hospital) && !anyNA(p$probability), "Incomplete crossfit hospital predictions")
        crossfit[[paste(type, r, sep = "_")]] <- p
      }
      statuses[[length(statuses) + 1L]] <- data.frame(model = paste0("AS_", type, "_crossfit"),
        repeat_id = r, available = available, reason = paste(reasons, collapse = "; "), scope = scope)
    }
  }
  all_crossfit <- bind_rows(crossfit)
  primary_crossfit <- if (nrow(all_crossfit)) all_crossfit[all_crossfit$repeat_id == 1L, , drop = FALSE] else data.frame()
  pred <- bind_rows(c(list(original), list(primary_crossfit), apparent))
  validate_prediction_frame(pred)
  repeat_metrics <- if (nrow(all_crossfit)) bind_rows(lapply(
    split(all_crossfit, interaction(all_crossfit$model, all_crossfit$repeat_id, drop = TRUE)), function(d) {
      values <- metric_vector(d$y, d$probability)
      data.frame(model = d$model[1], repeat_id = d$repeat_id[1], metric = names(values),
                 estimate = unname(values), n = nrow(d), scope = "Descriptive adaptation repeat stability")
    })) else data.frame()
  list(predictions = pred, parameters = bind_rows(parameters), status = bind_rows(statuses),
       fold_assignments = bind_rows(assignments), all_crossfit_predictions = all_crossfit,
       repeat_metrics = repeat_metrics)
}

as_calibration_outputs <- function(pred, cfg, seed, scope = "") {
  groups <- split(pred, interaction(pred$cohort, pred$model, drop = TRUE))
  calibration <- summaries <- vector("list", length(groups))
  for (i in seq_along(groups)) {
    d <- groups[[i]]
    current_scope <- if ("scope" %in% names(d) && length(unique(d$scope)) == 1L && !is.na(d$scope[1]))
      d$scope[1] else scope
    calibration[[i]] <- calibration_curve(d, cfg, seed + i * 10L)
    calibration[[i]]$cohort <- d$cohort[1]; calibration[[i]]$model <- d$model[1]
    calibration[[i]]$evaluation_scope <- current_scope
    summaries[[i]] <- calibration_summary(d, cfg, seed + i * 10L + 2L, current_scope)
  }
  list(calibration = bind_rows(calibration), summary = bind_rows(summaries))
}

step09_main <- function(cfg) {
  input <- read_state(cfg, "02"); final <- read_state(cfg, "06")
  internal <- read_state(cfg, "07"); community <- read_state(cfg, "08")
  hospital <- predict_bundle(final$bundle, input$cohorts$hospital, cohort = "hospital")
  validate_prediction_frame(hospital)
  scope <- "Restricted outpatient evaluation of frozen development models"
  out <- list(imputation_summary=as12_imputation_audit(input$cohorts$hospital,final$bundle$preprocess,cfg,"hospital_external"),
    hospital_predictions = hospital,
    hospital_performance = evaluate_predictions(hospital, cfg, cfg$seed + 90001L, scope),
    hospital_comparisons = paired_comparisons(hospital, cfg, cfg$seed + 90003L, scope = scope),
    hospital_score_comparisons = score_comparisons(hospital, cfg, cfg$seed + 90004L, scope = scope))
  all_predictions <- bind_rows(list(final$predictions, internal$primary_predictions,
                                   community$predictions, hospital))
  as_predictions <- all_predictions[all_predictions$model == "AS", , drop = FALSE]
  as_predictions$scope <- ifelse(as_predictions$cohort == "development",
    "Development apparent; fixed predictions; exploratory inference",
    ifelse(as_predictions$cohort == "internal_oof",
      "Nested OOF repeat 1; conditional fixed-prediction inference; no full algorithm uncertainty",
      "External validation of frozen development AS"))
  curves <- as_calibration_outputs(as_predictions, cfg, cfg$seed + 91000L)
  out$calibration <- curves$calibration
  out$calibration_metrics <- curves$summary
  updates <- crossfit_hospital_updates(hospital[hospital$model == "AS", , drop = FALSE],
                                      cfg, cfg$seed + 92000L)
  rp <- updates$predictions
  models <- unique(rp$model)
  perf <- vector("list", length(models))
  for (i in seq_along(models)) {
    d <- rp[rp$model == models[i], , drop = FALSE]
    scope_i <- paste(d$scope[1], "Fixed-prediction subject-bootstrap intervals; exploratory conditional inference")
    perf[[i]] <- evaluate_predictions(d, cfg, cfg$seed + 93000L + i, scope = scope_i)
  }
  comparisons <- list()
  for (family in c("crossfit", "apparent")) {
    targets <- models[grepl(paste0("_", family, "$"), models)]
    if (!length(targets)) next
    pairs <- lapply(targets, function(m) c(m, "AS_locked"))
    scope_i <- if (family == "crossfit")
      "Exploratory conditional-on-crossfit-predictions update comparison; not independent validation of final hospital update" else
      "Exploratory same-hospital apparent update comparison; positive monotone full-cohort updates preserve AUC"
    cmp <- paired_comparisons(rp[rp$model %in% c(targets, "AS_locked"), , drop = FALSE], cfg,
      cfg$seed + 94000L + match(family, c("crossfit", "apparent")), pairs = pairs, scope = scope_i)
    cmp$contrast_family <- family
    comparisons[[family]] <- cmp
  }
  update_curves <- as_calibration_outputs(rp, cfg, cfg$seed + 95000L)
  out$recalibration_predictions <- rp
  out$recalibration_performance <- bind_rows(perf)
  out$update_parameters <- updates$parameters
  out$update_status <- updates$status
  out$update_calibration <- update_curves$calibration
  out$update_calibration_metrics <- update_curves$summary

  # Report the same frozen predictions with the same bootstrap intervals in both displays.
  reuse_primary_intervals <- function(x, primary) {
    ref <- primary[primary$cohort == "hospital" & primary$model == "AS", , drop = FALSE]
    i <- which(x$cohort == "hospital" & x$model == "AS_locked")
    j <- match(x$metric[i], ref$metric)
    stopifnot(length(i) > 0L, length(i) == nrow(ref), !anyNA(j), !anyDuplicated(j),
              all(x$n[i] == ref$n[j]), all(x$events[i] == ref$events[j]),
              isTRUE(all.equal(x$estimate[i], ref$estimate[j], tolerance = 1e-8,
                               check.attributes = FALSE)))
    fields <- c("lower", "upper", "bootstrap_requested", "bootstrap_valid", "interval_ok")
    for (nm in intersect(fields, names(x))) x[[nm]][i] <- ref[[nm]][j]
    x
  }
  out$recalibration_performance <- reuse_primary_intervals(
    out$recalibration_performance, out$hospital_performance)
  out$update_calibration_metrics <- reuse_primary_intervals(
    out$update_calibration_metrics, out$calibration_metrics)
  out$update_comparisons <- bind_rows(comparisons)
  out$update_repeat_metrics <- updates$repeat_metrics
  out$update_fold_assignments <- updates$fold_assignments
  out$all_crossfit_predictions <- updates$all_crossfit_predictions
  public <- setdiff(names(out), c("hospital_predictions", "recalibration_predictions",
                                "update_fold_assignments", "all_crossfit_predictions"))
  for (nm in public) csv_out(out[[nm]], cfg, nm)
  csv_out(hospital, cfg, "hospital_predictions", private = TRUE)
  csv_out(rp, cfg, "hospital_recalibration_predictions", private = TRUE)
  csv_out(updates$fold_assignments, cfg, "hospital_update_fold_assignments", private = TRUE)
  csv_out(updates$all_crossfit_predictions, cfg, "hospital_update_all_crossfit_predictions", private = TRUE)
  out
}

# 10. Alternative LLN endpoint
map_lln_predictions <- function(pred, cohorts) {
  validate_prediction_frame(pred)
  reference <- bind_rows(cohorts)
  assert(all(c("key", "cohort", "lln_y") %in% names(reference)), "LLN linkage fields are missing")
  assert(!anyNA(reference$key) && !anyDuplicated(reference$key), "LLN linkage keys must be globally unique")
  ix <- match(pred$key, reference$key)
  assert(!anyNA(ix), "Unmatched LLN prediction key; no subjects may be silently dropped")
  expected_cohort <- as.character(pred$cohort)
  expected_cohort[expected_cohort == "internal_oof"] <- "development"
  assert(all(expected_cohort == as.character(reference$cohort[ix])), "Cross-cohort LLN prediction linkage")
  assert(all(!is.na(reference$lln_y[ix]) & reference$lln_y[ix] %in% 0:1),
         "Supplied LLN outcome must be observed binary 0/1 for every evaluated subject")
  out <- pred
  out$original_y <- out$y
  out$y <- as.integer(reference$lln_y[ix])
  out$endpoint <- "Supplied alternative follow-up LLN label"
  out$probability_target <- "Original observed-follow-up AFO type endpoint; transported target mismatch"
  out$models_refitted <- FALSE
  validate_prediction_frame(out)
  out
}

lln_endpoint_agreement <- function(cohorts) {
  bind_rows(lapply(cohorts, function(d) {
    assert(all(!is.na(d$y) & d$y %in% 0:1 & !is.na(d$lln_y) & d$lln_y %in% 0:1),
           "Endpoint agreement requires both observed binary labels")
    n <- nrow(d); agree <- mean(d$y == d$lln_y)
    expected <- mean(d$y) * mean(d$lln_y) + (1 - mean(d$y)) * (1 - mean(d$lln_y))
    data.frame(cohort = d$cohort[1], n = n, primary_events = sum(d$y), lln_events = sum(d$lln_y),
      primary0_lln0 = sum(d$y == 0 & d$lln_y == 0),
      primary0_lln1 = sum(d$y == 0 & d$lln_y == 1),
      primary1_lln0 = sum(d$y == 1 & d$lln_y == 0),
      primary1_lln1 = sum(d$y == 1 & d$lln_y == 1), agreement = agree,
      kappa = if (expected < 1) (agree - expected)/(1 - expected) else NA_real_,
      scope = paste("Descriptive agreement with supplied LLN endpoint; GLI norms not independently reconstructed;",
                    "baseline LLN obstruction cannot be excluded from available fields"))
  }))
}

lln_evaluation <- function(pred, cfg, seed, refitted = FALSE) {
  validate_prediction_frame(pred)
  cohorts <- unique(pred$cohort)
  performance <- comparisons <- score_comparison <- vector("list", length(cohorts))
  for (i in seq_along(cohorts)) {
    co <- cohorts[i]; d <- pred[pred$cohort == co, , drop = FALSE]
    scope <- if (!refitted) paste(
      "Original model evaluated against the supplied LLN endpoint. The fitted values target fixed-ratio obstruction.",
      if (co == "development") "development apparent, exploratory conditional inference" else
      if (co == "internal_oof") "primary nested OOF repeat 1, exploratory conditional fixed-prediction inference" else
        "external endpoint-transport sensitivity") else paste(
      "LLN-specific full-development search and model fitting.",
      if (co == "development") "development APPARENT; no nested internal inference for this LLN refit" else
        "independent external evaluation of frozen development LLN-specific models")
    performance[[i]] <- evaluate_predictions(d, cfg, seed + i * 10L, scope)
    comparisons[[i]] <- paired_comparisons(d, cfg, seed + i * 10L + 2L, scope = scope)
    score_comparison[[i]] <- score_comparisons(d, cfg, seed + i * 10L + 3L, scope = scope)
  }
  list(performance = bind_rows(performance),
       comparisons = bind_rows(comparisons), score_comparisons = bind_rows(score_comparison))
}

step10_main <- function(cfg) {
  input <- read_state(cfg, "02"); final <- read_state(cfg, "06")
  internal <- read_state(cfg, "07"); community <- read_state(cfg, "08")
  hospital <- read_state(cfg, "09")
  frozen <- map_lln_predictions(bind_rows(list(final$predictions, internal$primary_predictions,
    community$predictions, hospital$hospital_predictions)), input$cohorts)
  evaluated <- lln_evaluation(frozen, cfg, cfg$seed + 100000L, refitted = FALSE)
  out <- list(frozen_predictions = frozen, frozen_performance = evaluated$performance,
    frozen_comparisons = evaluated$comparisons,
    frozen_score_comparisons = evaluated$score_comparisons,
    endpoint_agreement = lln_endpoint_agreement(input$cohorts),
    refit = list(enabled = isTRUE(cfg$lln_refit), status = "disabled by configuration"))
  if (isTRUE(cfg$lln_refit)) {
    cohorts <- lapply(input$cohorts, function(d) {
      assert(all(!is.na(d$lln_y) & d$lln_y %in% 0:1), "LLN refit requires observed LLN endpoints")
      d$original_y <- d$y; d$y <- as.integer(d$lln_y); d
    })
    dev <- cohorts$development
    cat("LLN sensitivity: starting complete development-only ranking/tuning/refit\n"); flush.console()
    search <- search_models(dev, cfg, cfg$seed + 101000L, label = "lln_refit_development")
    bundle <- fit_bundle(dev, search, cfg, cfg$seed + 102000L, label = "lln_refit_development")
    predictions <- bind_rows(lapply(names(cohorts), function(co)
      predict_bundle(bundle, cohorts[[co]], cohort = co)))
    predictions$endpoint <- "Supplied alternative follow-up LLN label"
    predictions$probability_target <- "Supplied observed-follow-up LLN endpoint"
    predictions$models_refitted <- TRUE
    refit_eval <- lln_evaluation(predictions, cfg, cfg$seed + 103000L, refitted = TRUE)
    out$refit <- c(list(enabled = TRUE, status = "complete", predictions = predictions,
      bundle = bundle, selected = search$selected, summary = search$summary,
      parsimony = search$parsimony, reference_parsimony = search$reference_parsimony,
      fold_results = search$fold_results, ranking = search$ranking,
      search_diagnostics = search$diagnostics, resampling_audit = search$resampling,
      search_repeat_metrics = search$repeat_metrics,
      score_table = bundle$score_model$score_table,
      fitting_cohort = "development", endpoint = "Supplied LLN label",
      internal_scope = "Development apparent; no nested internal inference performed"), refit_eval)
    # An optional explicitly enabled nested refit is kept separate. It is never
    # implied by the ordinary LLN development apparent results.
    if (isTRUE(cfg$lln_nested)) {
      out$refit$nested <- nested_validation(dev, cfg, cfg$seed + 104000L, "lln_refit")
      out$refit$internal_scope <- "Optional explicitly enabled LLN nested validation stored separately"
      csv_out(out$refit$nested$predictions, cfg, "lln_refit_nested_predictions", private = TRUE)
      for (nm in c("performance", "comparisons", "score_comparisons",
                   "repeat_metrics", "selections", "search_summary", "search_fold_results",
                   "search_diagnostics", "resampling_audit"))
        csv_out(out$refit$nested[[nm]], cfg, paste0("lln_refit_nested_", nm))
    }
    for (nm in c("performance", "comparisons", "score_comparisons",
                 "selected", "summary", "parsimony", "reference_parsimony", "fold_results",
                 "search_diagnostics", "resampling_audit", "search_repeat_metrics",
                 "ranking", "score_table"))
      csv_out(out$refit[[nm]], cfg, paste0("lln_refit_", nm))
    csv_out(predictions, cfg, "lln_refit_predictions", private = TRUE)
  }
  for (nm in c("frozen_performance", "frozen_comparisons",
               "frozen_score_comparisons", "endpoint_agreement"))
    csv_out(out[[nm]], cfg, paste0("lln_", nm))
  csv_out(frozen, cfg, "lln_frozen_predictions", private = TRUE)
  out
}

# 11. Figures
plot_bind <- function(xs) {
  xs <- Filter(function(x) is.data.frame(x) && nrow(x) > 0L, xs)
  if (!length(xs)) return(data.frame())
  bind_rows(xs)
}

plot_labels <- c(age = "Age (years)", gender = "Sex",
  weight = "Weight (kg)", height = "Height (cm)", BMI = "BMI (kg/m2)",
  smoking = "Smoking", FEV1_FVC = "FEV1/FVC", FEV1_pp = "FEV1 (% predicted)",
  PEF_pp = "PEF (% predicted)", MEF75_pp = "MEF75 (% predicted)",
  MMEF_pp = "MMEF (% predicted)", MEF50_pp = "MEF50 (% predicted)",
  MEF25_pp = "MEF25 (% predicted)", PRISm = "PRISm")
plot_cohorts <- c(development = "Development (apparent)", internal_oof = "Internal validation",
  community = "Community validation", hospital = "Hospital evaluation")
plot_models <- c(AS = "AutoScore (integer 100)", AS_RAW = "AutoScore (raw)",
  AS_LINEAR = "AutoScore (exact scaling)", LR1 = "LR1: continuous FEV1/FVC", LR2 = "LR2: selected predictors",
  AS_locked = "Locked AutoScore", AS_intercept_crossfit = "Intercept update (crossfit)",
  AS_intercept_slope_crossfit = "Intercept + slope (crossfit)",
  AS_intercept_apparent = "Intercept update (apparent)",
  AS_intercept_slope_apparent = "Intercept + slope (apparent)")
plot_colors <- c(AS = "#176B86", LR1 = "#AA5632", LR2 = "#6D649B", AS_RAW = "#697883",
  AS_LINEAR = "#B29347", AS_locked = "#176B86", AS_intercept_crossfit = "#AA5632",
  AS_intercept_slope_crossfit = "#6D649B", AS_intercept_apparent = "#AA5632",
  AS_intercept_slope_apparent = "#6D649B")

plot_label <- function(x, dictionary = plot_labels) {
  y <- unname(dictionary[as.character(x)])
  y[is.na(y)] <- as.character(x)[is.na(y)]
  y
}
plot_num <- function(x, digits = 3L) {
  out <- rep("NE", length(x)); ok <- is.finite(suppressWarnings(as.numeric(x)))
  out[ok] <- formatC(as.numeric(x[ok]), format = "f", digits = digits)
  out
}
plot_p <- function(x) {
  if (!length(x) || !is.finite(x[1L])) return("NE")
  if (x[1L] < .001) return("<0.001")
  paste0("=", formatC(x[1L], format = "f", digits = 3L))
}
plot_ci <- function(perf, co, model, metric, digits = 3L) {
  if (!is.data.frame(perf) || !nrow(perf)) return("NE")
  d <- perf[perf$cohort == co & perf$model == model & perf$metric == metric, , drop = FALSE]
  if (!nrow(d)) return("NE")
  if (all(c("lower", "upper") %in% names(d)))
    paste0(plot_num(d$estimate[1L], digits), " (", plot_num(d$lower[1L], digits), " to ", plot_num(d$upper[1L], digits), ")")
  else plot_num(d$estimate[1L], digits)
}

plot_theme <- function(size = 10) {
  ggplot2::theme_classic(base_size = size, base_family = "sans") +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = size + 1, margin = ggplot2::margin(b = 6)),
      plot.subtitle = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(size = size), axis.text = ggplot2::element_text(color = "#27323B"),
      axis.line = ggplot2::element_line(linewidth = .35, color = "#65727D"),
      axis.ticks = ggplot2::element_line(linewidth = .3, color = "#65727D"),
      legend.position = "bottom", legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = size - 1.5),
      legend.key.width = grid::unit(.32, "in"), legend.key.height = grid::unit(.14, "in"),
      plot.margin = ggplot2::margin(8, 10, 8, 8), strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold", color = "#27323B"))
}
plot_empty <- function(title, text = "Not estimable from saved results") {
  ggplot2::ggplot() + ggplot2::annotate("text", x = 0, y = 0, label = text, size = 3.4, color = "#65727D") +
    ggplot2::xlim(-1, 1) + ggplot2::ylim(-1, 1) + ggplot2::labs(title = title) +
    ggplot2::theme_void(base_family = "sans") + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))
}

plot_roc_coordinates <- function(d) {
  d <- d[is.finite(d$probability) & d$y %in% c(0L, 1L), , drop = FALSE]
  if (!nrow(d) || length(unique(d$y)) != 2L) return(data.frame())
  d <- d[order(-d$probability), , drop = FALSE]
  last <- !duplicated(d$probability, fromLast = TRUE)
  data.frame(fpr = c(0, cumsum(d$y == 0L)[last] / sum(d$y == 0L)),
             tpr = c(0, cumsum(d$y == 1L)[last] / sum(d$y == 1L)))
}
plot_saved_p <- function(comp, co, a, b) {
  if (!is.data.frame(comp) || !nrow(comp) || !all(c("cohort", "model_a", "model_b", "metric", "p_raw") %in% names(comp))) return(NA_real_)
  d <- comp[comp$cohort == co & comp$metric == "AUC" &
    ((comp$model_a == a & comp$model_b == b) | (comp$model_a == b & comp$model_b == a)), , drop = FALSE]
  if (nrow(d)) d$p_raw[1L] else NA_real_
}
plot_roc <- function(pred, perf, comp, co, title, models = c("AS", "LR1", "LR2"), reference = "AS", p_label = TRUE) {
  d <- pred[pred$cohort == co & pred$model %in% models, , drop = FALSE]
  if (!nrow(d)) return(plot_empty(title))
  assert(!anyDuplicated(paste(d$key, d$model)), paste("Repeated subject in ROC panel", co))
  coords <- plot_bind(lapply(models, function(m) {
    q <- plot_roc_coordinates(d[d$model == m, , drop = FALSE])
    if (nrow(q)) q$model <- m
    q
  }))
  if (!nrow(coords)) return(plot_empty(title, "ROC not estimable: endpoint has one class"))
  labels <- setNames(vapply(models, function(m) {
    short <- if (m == "AS") "AutoScore" else if (m == "LR1") "LR1" else if (m == "LR2") "LR2" else
      sub(" \\(crossfit\\)", "", plot_label(m, plot_models))
    out <- paste0(short, ": ", plot_ci(perf, co, m, "AUC"))
    if (p_label && m != reference) out <- paste0(out, "; P", plot_p(plot_saved_p(comp, co, reference, m)))
    out
  }, character(1)), models)
  ggplot2::ggplot(coords, ggplot2::aes(fpr, tpr, color = model)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, color = "#B5BDC3", linewidth = .45, linetype = 2) +
    ggplot2::geom_path(linewidth = .85) + ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, .25)) + ggplot2::scale_y_continuous(breaks = seq(0, 1, .25)) +
    ggplot2::scale_color_manual(values = plot_colors, breaks = models, limits = models, labels = labels, drop = FALSE) +
    ggplot2::guides(color = ggplot2::guide_legend(ncol = 1, byrow = TRUE)) +
    ggplot2::labs(title = title, x = "1 - Specificity", y = "Sensitivity") +
    plot_theme() + ggplot2::theme(legend.text = ggplot2::element_text(size = 7.1), legend.spacing.y = grid::unit(0, "pt"))
}

plot_calibration <- function(curves, co, title, models = "AS", perf = NULL) {
  if (!is.data.frame(curves) || !nrow(curves)) return(plot_empty(title))
  d <- curves[curves$cohort == co & curves$model %in% models, , drop = FALSE]
  if (!nrow(d)) return(plot_empty(title))
  smooth <- d[d$kind == "smooth", , drop = FALSE]; groups <- d[d$kind == "group", , drop = FALSE]
  p <- ggplot2::ggplot() + ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2, color = "#9AA6AF", linewidth = .45)
  if (nrow(smooth)) p <- p +
    ggplot2::geom_ribbon(data = smooth, ggplot2::aes(probability, ymin = lower, ymax = upper, fill = model), alpha = .13, color = NA, na.rm = TRUE) +
    ggplot2::geom_line(data = smooth, ggplot2::aes(probability, observed, color = model), linewidth = .85, na.rm = TRUE)
  if (nrow(groups) && length(models) == 1L) p <- p +
    ggplot2::geom_errorbar(data = groups, ggplot2::aes(probability, ymin = lower, ymax = upper, color = model), width = .008, linewidth = .35, na.rm = TRUE) +
    ggplot2::geom_point(data = groups, ggplot2::aes(probability, observed, color = model), size = 1.6, na.rm = TRUE)
  p + ggplot2::scale_color_manual(values = plot_colors, breaks = models, labels = plot_label(models, plot_models)) +
    ggplot2::scale_fill_manual(values = plot_colors, guide = "none") +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, .25)) + ggplot2::scale_y_continuous(breaks = seq(0, 1, .25)) +
    ggplot2::guides(color = ggplot2::guide_legend(ncol = 1)) +
    ggplot2::labs(title = title, x = "Fitted value for observed follow-up", y = "Observed event proportion") +
    plot_theme() + ggplot2::theme(legend.text = ggplot2::element_text(size = 7.1)) +
    (if (length(models) == 1L) ggplot2::theme(legend.position = "none") else ggplot2::theme())
}

plot_probability_histogram <- function(predictions, title, colors) {
  # These are descriptive relative frequencies, not a second calibration fit.
  cuts <- seq(0, 1, by = .05)
  rows <- lapply(split(predictions, predictions$series), function(d) {
    assert(all(is.finite(d$probability) & d$probability >= 0 & d$probability <= 1),
      "Probability histogram received invalid predictions")
    h <- graphics::hist(d$probability, breaks = cuts, right = FALSE, include.lowest = TRUE, plot = FALSE)
    data.frame(series = d$series[1L], xmin = head(cuts, -1L), xmax = tail(cuts, -1L),
      proportion = h$counts / sum(h$counts))
  })
  hist_data <- plot_bind(rows)
  ggplot2::ggplot(hist_data) +
    ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = proportion,
      fill = series), alpha = .48, color = "white", linewidth = .15) +
    ggplot2::scale_fill_manual(values = colors, guide = "none") +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, .25)) +
    ggplot2::coord_cartesian(xlim = c(0, 1), expand = FALSE) +
    ggplot2::labs(title = title, x = NULL, y = NULL) +
    plot_theme(9) + ggplot2::theme(axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(), axis.line = ggplot2::element_blank(),
      legend.position = "none", plot.margin = ggplot2::margin(4, 5, 0, 5))
}

plot_transport_calibration <- function(states, hospital_model, title) {
  development <- states[["06"]]$predictions
  development <- development[development$model == "AS", , drop = FALSE]
  h <- states[["09"]]
  hospital <- if (hospital_model == "AS") h$hospital_predictions else h$recalibration_predictions
  hospital <- hospital[hospital$model == hospital_model, , drop = FALSE]
  dc <- h$calibration[h$calibration$cohort == "development" & h$calibration$model == "AS", , drop = FALSE]
  hc <- if (hospital_model == "AS")
    h$calibration[h$calibration$cohort == "hospital" & h$calibration$model == "AS", , drop = FALSE] else
    h$update_calibration[h$update_calibration$cohort == "hospital" &
      h$update_calibration$model == hospital_model, , drop = FALSE]
  if (!nrow(hospital) || !nrow(hc)) return(plot_empty(title, "Hospital update unavailable; see numeric status audit"))
  assert(!anyDuplicated(development$key) && !anyDuplicated(hospital$key),
    "Hospital histogram must use one prediction per patient, never pooled repeats")
  development$series <- "Development"; hospital$series <- "Hospital"
  dc$series <- "Development"; hc$series <- "Hospital"
  risks <- plot_bind(list(development[c("probability", "series")], hospital[c("probability", "series")]))
  curves <- plot_bind(list(dc, hc)); curves <- curves[curves$kind == "smooth", , drop = FALSE]
  colors <- c(Development = "#8294BD", Hospital = "#EF9B7C")
  labels <- c(Development = "Development (apparent)",
    Hospital = if (hospital_model == "AS") "Hospital (frozen score)" else "Hospital (crossfit update)")
  hist <- plot_probability_histogram(risks, title, colors)
  curve <- ggplot2::ggplot(curves, ggplot2::aes(probability, observed, color = series)) +
    ggplot2::geom_abline(intercept = 0, slope = 1, linewidth = .45, linetype = 3, color = "#87929A") +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper, fill = series),
      alpha = .26, color = NA, na.rm = TRUE) +
    ggplot2::geom_line(linewidth = .75, na.rm = TRUE) +
    ggplot2::scale_color_manual(values = colors, breaks = names(labels), labels = labels) +
    ggplot2::scale_fill_manual(values = colors, guide = "none") +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, .25)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, .25)) +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::guides(color = ggplot2::guide_legend(ncol = 1)) +
    ggplot2::labs(x = "Fitted value for observed follow-up", y = "Observed AFO proportion", color = NULL) +
    plot_theme(9) + ggplot2::theme(legend.text = ggplot2::element_text(size = 7.3),
      plot.margin = ggplot2::margin(0, 5, 3, 5))
  patchwork::wrap_plots(hist, curve, ncol = 1, heights = c(1, 4.1))
}

# Optional counts from the screening review. They are never used for model fitting.
quality_review <- function(a) {
  nm <- c("fluctuation_failed_qc", "site_development", "site_community")
  core <- c("cohort","screened",paste0("excluded",1:4))
  assert(setequal(names(a),core) || setequal(names(a),c(core,nm)),
         "Use the screening template with counts by recruitment cohort")
  if(!any(nm %in% names(a)))return(NULL)
  assert(all(nm %in% names(a)) && sum(a$cohort=="community")==1L,
         "Incomplete community review in the flow file")
  x <- a[a$cohort=="community",c("excluded3",nm),drop=FALSE]
  u <- unlist(x,use.names=FALSE)
  assert(is.numeric(u) && all(is.finite(u) & u>=0 & u==floor(u)) &&
         u[1]==sum(u[-1]),"The fluctuation exclusion and review counts disagree")
  x
}

plot_flow <- function(states, cfg) {
  groups <- states[["02"]]$cohorts
  hist <- states[["02"]]$hospital_history
  n <- vapply(groups, nrow, integer(1))
  total <- nrow(hist$full)
  removed <- nrow(hist$with_record)
  eligible <- c(sum(n[c("development", "community")]), total)
  stopifnot(total - removed == n[["hospital"]])
  count <- function(k) format(k, big.mark = ",", scientific = FALSE, trim = TRUE)
  label <- function(k) paste0("(n = ", count(k), ")")
  events <- function(d) {
    stopifnot(all(d$y %in% c(0, 1)))
    paste0("AFO ", count(sum(d$y == 1)), " / No AFO ", count(sum(d$y == 0)))
  }
  stopifnot(sum(hist$full$y) == sum(groups$hospital$y) + sum(hist$with_record$y))
  screened <- !is.null(cfg$flow)
  if (screened) {
    a <- read.csv(cfg$flow, check.names = FALSE)
    stopifnot(nrow(a) == 2L, setequal(a$cohort, c("community", "hospital")))
    a <- a[match(c("community", "hospital"), a$cohort), ]
    e <- as.matrix(a[paste0("excluded", 1:4)])
    stopifnot(all(e >= 0), all(e == floor(e)), e[2, 4] == 0,
              all(a$screened - rowSums(e) == eligible))
    left <- a$screened[1] - cumsum(e[1, ])
    right <- a$screened[2] - cumsum(e[2, ])
    qc <- quality_review(a)
  }
  # The main paths run downwards. Side arrows point to exclusions.
  width <- 1080
  height <- if (screened) 810 else 425
  family <- if (.Platform$OS.type == "windows") "Calibri" else "sans"
  gr <- list()
  add <- function(g) gr[[length(gr) + 1L]] <<- g
  X <- function(x) x / width
  Y <- function(y) 1 - y / height
  stroke <- grid::gpar(col = "black", fill = "white", lwd = 1.05, lineend = "butt", linejoin = "mitre")
  text_at <- function(x, y, txt, size = 11.8, bold = FALSE) {
    add(grid::textGrob(txt, X(x), Y(y), just = "centre",
      gp = grid::gpar(fontfamily = family, fontsize = size, fontface = if (bold) 2 else 1,
                      col = "black", lineheight = 1.08)))
  }
  box <- function(x, y, w, h, txt, size = 11.8) {
    add(grid::rectGrob(X(x), Y(y), w / width, h / height, gp = stroke))
    if (nzchar(txt)) text_at(x, y, txt, size)
  }
  branch <- function(x1, y1, x2, y2, tip = TRUE) {
    arrow <- if (tip) grid::arrow(angle = 30, length = grid::unit(2.05, "mm"), type = "open") else NULL
    add(grid::segmentsGrob(X(x1), Y(y1), X(x2), Y(y2), gp = stroke, arrow = arrow))
  }
  down <- function(x, y1, y2) branch(x, y1, x, y2)
  side <- function(x, y, txt, h, w = 268, size = 11.8) {
    edge <- if (x == L) 254 else 798
    branch(x, y, edge, y)
    box(edge + w / 2, y, w, h, txt, size)
  }
  L <- 144
  H <- 702
  if (screened) {
    text_at(269, 23, "Community cohort (2019\u20132024)", 15.4, TRUE)
    text_at(811, 23, "Hospital cohort (2010\u20132020)", 15.4, TRUE)
    box(L, 90, 272, 78, paste("Participants with at least", "two spirometry tests", label(a$screened[1]), sep = "\n"))
    box(H, 90, 272, 78, paste("Outpatients with at least", "two spirometry tests", label(a$screened[2]), sep = "\n"))
    down(L, 129, 198)
    side(L, 163, paste("Classified as healthy", label(e[1, 1]), sep = "\n"), 54)
    box(L, 217, 237, 38, paste("Remaining", label(left[1])))
    down(L, 236, 311)
    side(L, 273, paste("Did not meet sSAD criteria", label(e[1, 2]), sep = "\n"), 55)
    box(L, 330, 237, 38, paste("With sSAD", label(left[2])))
    down(L, 349, 503)
    if (is.null(qc)) {
      side(L, 426, paste("Fluctuating FEV1/FVC", label(e[1, 3]), sep = "\n"), 56)
    } else {
      nq <- qc$site_development + qc$site_community
      branch(L, 385, 254, 385)
      box(388, 426, 268, 134, "")
      text_at(388, 385, paste("Fluctuating FEV1/FVC", label(e[1, 3]), sep = "\n"))
      branch(254, 411, 522, 411, FALSE)
      text_at(388, 452, paste0(count(qc$fluctuation_failed_qc), " failed quality review\n",
        count(nq), " in sensitivity analysis\n(", count(qc$site_development),
        " development, ", count(qc$site_community), " validation)"), 10.95)
    }
    box(L, 522, 237, 38, paste("With sSAD", label(left[3])))
    down(L, 541, 617)
    side(L, 579, paste("Spirometry grade C or lower", label(e[1, 4]), sep = "\n"), 56)
    box(L, 647, 268, 60, paste("Primary community sample", label(left[4]), sep = "\n"))
    down(H, 129, 198)
    side(H, 163, paste("Did not meet sSAD criteria", label(e[2, 1]), sep = "\n"), 54)
    box(H, 217, 237, 38, paste("With sSAD", label(right[1])))
    down(H, 236, 352)
    side(H, 294, paste("Interval between tests", "<1 year or fluctuating", "FEV1/FVC", label(e[2, 2]), sep = "\n"), 99)
    box(H, 371, 237, 38, paste("With sSAD", label(right[2])))
    down(H, 390, 480)
    side(H, 435, paste("Spirometry grade C or lower", label(e[2, 3]), sep = "\n"), 56)
    box(H, 522, 278, 84, paste("Full outpatient cohort", paste("Sensitivity analysis", label(total)), events(hist$full), sep = "\n"))
  } else {
    text_at(269, 27, "Community cohorts", 15.4, TRUE)
    text_at(811, 27, "Hospital cohort", 15.4, TRUE)
    box(L, 134, 268, 68, paste("Community sample", label(eligible[1]), sep = "\n"))
    box(H, 134, 278, 84, paste("Full outpatient cohort", paste("Sensitivity analysis", label(total)), events(hist$full), sep = "\n"))
  }
  foot <- height - 57
  top <- foot - 48
  split <- if (screened) 690 else 242
  down(L, if (screened) 677 else 168, top)
  branch(L, split, 403, split, FALSE)
  down(403, split, top)
  down(H, if (screened) 564 else 176, top)
  side(H, if (screened) 635 else 242, paste("Recorded pulmonary disease", "or prior lung surgery", "by baseline", label(removed), sep = "\n"), 100)
  final <- function(x, w, group, title, site) {
    box(x, foot, w, 96, paste(title, site, label(n[[group]]), events(groups[[group]]), sep = "\n"), 11.25)
  }
  if (screened) {
    final(136, 256, "development", "Development cohort", "Pidu and Longquanyi")
    final(403, 260, "community", "Community validation cohort", "Mianzhu")
    final(H, 278, "hospital", "Primary hospital evaluation", "West China Hospital")
  } else {
    final(136, 256, "development", "Development cohort", "Community screening")
    final(403, 260, "community", "Community validation cohort", "Community screening")
    final(H, 278, "hospital", "Primary hospital evaluation", "Respiratory outpatients")
  }
  do.call(grid::grobTree, gr)
}


plot_ranking <- function(ranking, cfg) {
  assert(setequal(as.character(ranking$variable), cfg$candidates), "Ranking figure must include every candidate variable.")
  ranking <- ranking[order(ranking$rank), , drop=FALSE]
  ranking$label <- factor(plot_label(ranking$variable), levels=rev(plot_label(ranking$variable)))
  p <- ggplot2::ggplot(ranking, ggplot2::aes(importance, label)) +
    ggplot2::geom_col(fill="#0072B2", width=.64)
  if (all(c("lower","upper") %in% names(ranking))) p <- p +
    ggplot2::geom_errorbar(ggplot2::aes(xmin=lower, xmax=upper), orientation="y",
      width=.26, color="#27323B", linewidth=.5, na.rm=TRUE)
  p + ggplot2::labs(title="Variable importance", x="Mean decrease in Gini impurity", y=NULL) +
    plot_theme() + ggplot2::theme(axis.text.y=ggplot2::element_text(size=10))
}
plot_parsimony <- function(search) {
  d <- search$parsimony
  assert(setequal(d$k, 1:11), "Parsimony display requires all saved K=1 through 11.")
  d <- d[order(d$k), , drop=FALSE]
  if ("eligible" %in% names(d)) d$AUC[!d$eligible] <- NA_real_
  if ("status" %in% names(d)) d$AUC[d$status %in% c("not_estimable","failed")] <- NA_real_
  observed <- d$AUC[is.finite(d$AUC)]
  assert(all(observed >= 0 & observed <= 1), "Saved AUC lies outside 0-1.")
  # A line plot uses an explicitly labelled local AUC axis; no estimates change.
  if (length(observed)) {
    span <- diff(range(observed))
    pad <- max(.005, .1 * span)
    ticks <- pretty(range(observed) + c(-pad, pad), n=5)
    ticks <- ticks[ticks >= 0 & ticks <= 1]
    y_limits <- range(c(ticks, pmax(0, min(observed)-pad), pmin(1, max(observed)+pad)))
  } else {
    ticks <- seq(0, 1, .2)
    y_limits <- c(0, 1)
  }
  chosen <- search$selected$k
  assert(length(chosen) == 1L && is.finite(chosen) && chosen %in% d$k,
    "A single frozen selected K is required for the vertical selection line.")
  p <- ggplot2::ggplot(d, ggplot2::aes(k, AUC, group=1)) +
    ggplot2::geom_vline(xintercept=chosen, linetype="dashed",
      color="#737B83", linewidth=.6) +
    ggplot2::geom_line(color="#0072B2", linewidth=.85, na.rm=TRUE) +
    ggplot2::geom_point(color="#0072B2", shape=16, size=2.5, na.rm=TRUE) +
    ggplot2::scale_x_continuous(breaks=1:11, limits=c(.7,11.3)) +
    ggplot2::scale_y_continuous(limits=y_limits, breaks=ticks,
      expand=ggplot2::expansion(mult=c(.02,.02))) +
    ggplot2::labs(title="Parsimony analysis", x="Number of predictors (K)", y="Mean inner OOF AUC") +
    plot_theme()
  missing <- d[!is.finite(d$AUC), , drop=FALSE]
  if (nrow(missing)) p <- p + ggplot2::geom_text(data=missing,
    ggplot2::aes(x=k,y=y_limits[1L],label="NE"),inherit.aes=FALSE,
    vjust=-.4,size=3,color="#9A4E35")
  p
}

plot_method_curves <- function(search) {
  d <- search$summary
  if (!is.data.frame(d) || !nrow(d)) return(plot_empty("All-K candidate methods"))
  assert(all(c("k", "AUC", "recipe", "balance") %in% names(d)), "Saved candidate summary is incomplete.")
  if ("valid_folds" %in% names(d) && "total_folds" %in% names(d)) d$AUC[d$valid_folds < d$total_folds] <- NA_real_
  d$recipe <- factor(d$recipe, levels = c("quantile", "quartile", "rounded"))
  d <- d[order(d$recipe, d$balance, d$k), , drop = FALSE]
  ggplot2::ggplot(d, ggplot2::aes(k, AUC, color = balance, group = balance)) +
    ggplot2::geom_line(linewidth = .65, na.rm = TRUE) + ggplot2::geom_point(size = 1.3, na.rm = TRUE) +
    ggplot2::facet_wrap(~recipe, nrow = 1) + ggplot2::scale_x_continuous(breaks = 1:11) +
    ggplot2::scale_color_manual(values = c(None = "#176B86", ROS = "#AA5632", SMOTE = "#6D649B", ADASYN = "#71905A", SMOTE_Tomek = "#B29347")) +
    ggplot2::labs(title = "Candidate models",
      x = "Requested number of predictors (K)", y = "Mean inner OOF AUC") + plot_theme() +
    ggplot2::guides(color = ggplot2::guide_legend(nrow = 1))
}

plot_conversion <- function(states) {
  t <- states[["06"]]$score_table
  assert(all(c("raw_points", "exact_percent_points", "points", "variable") %in% names(t)), "Saved score conversion columns are required.")
  a <- ggplot2::ggplot(t, ggplot2::aes(raw_points, exact_percent_points)) +
    ggplot2::geom_point(size = 2.5, color = "#176B86", alpha = .75) +
    ggplot2::labs(title = "Exact proportional conversion", x = "Raw category points", y = "Exact percentage category points") + plot_theme()
  b <- ggplot2::ggplot(t, ggplot2::aes(exact_percent_points, points)) +
    ggplot2::geom_abline(intercept = 0, slope = 1, color = "#9AA6AF", linetype = 2, linewidth = .45) +
    ggplot2::geom_point(size = 2.5, color = "#AA5632", alpha = .75) +
    ggplot2::labs(title = "Final integer allocation", x = "Exact percentage category points", y = "Final integer category points") + plot_theme()
  patchwork::wrap_plots(a, b, nrow = 1) + patchwork::plot_annotation(tag_levels = "A")
}

plot_stability <- function(states, cfg) {
  r <- states[["04"]]$ranking
  if ("top3_frequency" %in% names(r)) {
    r$label <- factor(plot_label(r$variable), levels = rev(plot_label(r$variable[order(r$rank)])))
    p1 <- ggplot2::ggplot(r, ggplot2::aes(top3_frequency, label)) + ggplot2::geom_col(fill = "#176B86", width = .65) +
      ggplot2::scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, .25)) +
      ggplot2::labs(title = "Ranking stability", x = "Frequency among top 3", y = NULL) + plot_theme()
  } else p1 <- plot_empty("Descriptive ranking stability", "Ranking-frequency summary was not saved")
  d <- states[["07"]]$repeat_metrics
  if (is.data.frame(d) && all(c("repeat_id", "model", "metric", "estimate") %in% names(d))) {
    d <- d[d$metric == "AUC" & d$model %in% c("AS", "LR1", "LR2"), , drop = FALSE]
    p3 <- ggplot2::ggplot(d, ggplot2::aes(repeat_id, estimate, color = model, group = model)) +
      ggplot2::geom_line(linewidth = .7) + ggplot2::geom_point(size = 2.3) +
      ggplot2::scale_color_manual(values = plot_colors, breaks = c("AS", "LR1", "LR2")) +
      ggplot2::scale_x_continuous(breaks = seq_len(cfg$outer_repeats)) +
      ggplot2::labs(title = "Validation stability", x = "Outer repeat", y = "Out-of-fold AUC") + plot_theme()
  } else p3 <- plot_empty("Nested-validation repeat stability", "See saved repeat metrics in companion workbook")
  patchwork::wrap_plots(p1, p3, nrow = 1, widths = c(1.25, 1)) + patchwork::plot_annotation(tag_levels = "A")
}

step11_main <- function(cfg) {
  for (pkg in c("ggplot2", "patchwork")) assert(requireNamespace(pkg, quietly = TRUE), paste("Install required package", pkg))
  states <- setNames(lapply(sprintf("%02d", 2:10), function(i) read_state(cfg, i)), sprintf("%02d", 2:10))
  pred <- plot_bind(list(states[["06"]]$predictions, states[["07"]]$primary_predictions,
    states[["08"]]$predictions, states[["09"]]$hospital_predictions))
  perf <- plot_bind(list(states[["06"]]$performance, states[["07"]]$performance,
    states[["08"]]$performance, states[["09"]]$hospital_performance))
  comps <- plot_bind(list(states[["06"]]$comparisons, states[["07"]]$comparisons,
    states[["08"]]$comparisons, states[["09"]]$hospital_comparisons))
  assert(!anyDuplicated(paste(pred$cohort, pred$key, pred$model)), "Publication panels cannot pool repeated participant predictions.")
  cal <- states[["09"]]$calibration
  figures <- list(); plots <- list()
  folder <- file.path(cfg$output_dir, "figures")
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  savefig<-function(name,p,w,h){
    dest<-file.path(folder,name)
    ggplot2::ggsave(paste0(dest,".png"),p,width=w,height=h,dpi=if (name=="Figure1") 600L else cfg$plot_dpi,device=ragg::agg_png,bg="white")
    ggplot2::ggsave(paste0(dest,".pdf"),p,width=w,height=h,device=grDevices::cairo_pdf,bg="white")
    figures[[name]]<<-data.frame(figure=name,width=w,height=h)
  }
  pair<-function(x,y)patchwork::wrap_plots(x,y,ncol=2)+patchwork::plot_annotation(tag_levels="A")
  search<-states[["05"]]
  savefig("Figure1", plot_flow(states, cfg), 10, if (is.null(cfg$flow)) 10 * 425 / 1080 else 7.5)
  savefig("Figure2",patchwork::wrap_plots(plot_ranking(states[["04"]]$ranking,cfg),
    plot_parsimony(search),ncol=1,heights=c(1.15,1))+patchwork::plot_annotation(tag_levels="A"),8.3,8.7)
  panel<-function(co,name)list(plot_roc(pred,perf,comps,co,paste(name,"ROC"),p_label=FALSE),
    plot_calibration(cal,co,paste(name,"calibration"),perf=perf))
  savefig("Figure3",patchwork::wrap_plots(panel("community","Community"),ncol=2)+
    patchwork::plot_annotation(tag_levels="A"),9.5,5.6)
  u<-states[["09"]];um<-c("AS_locked","AS_intercept_crossfit","AS_intercept_slope_crossfit")
  top<-patchwork::wrap_plots(plot_transport_calibration(states,"AS","A  Frozen score"),
    plot_transport_calibration(states,"AS_intercept_crossfit","B  Intercept update"),
    plot_transport_calibration(states,"AS_intercept_slope_crossfit","C  Joint update"),ncol=3)
  bottom<-patchwork::wrap_plots(plot_roc(pred,perf,comps,"hospital","D  Original models",p_label=FALSE),
    plot_roc(u$recalibration_predictions,u$recalibration_performance,u$update_comparisons,"hospital",
      "E  Hospital updates",models=um,reference="AS_locked",p_label=FALSE),ncol=2)
  savefig("Figure4",patchwork::wrap_plots(top,bottom,ncol=1,heights=c(1.12,1)),11.8,10.0)
  savefig("FigureS1",plot_method_curves(search),11.6,5.4)
  savefig("FigureS2",plot_stability(states,cfg),10.5,5.3)
  savefig("FigureS3",plot_conversion(states),10.4,5.2)
  savefig("FigureS4",patchwork::wrap_plots(c(panel("development","Development"),panel("internal_oof","Internal")),
    ncol=2)+patchwork::plot_annotation(tag_levels="A"),9.5,10.1)
  lln<-states[["10"]]
  panels<-lapply(c("development","internal_oof","community","hospital"),function(co)
    plot_roc(lln$frozen_predictions,lln$frozen_performance,lln$frozen_comparisons,co,
      paste0(plot_label(co,plot_cohorts),": LLN"),p_label=FALSE))
  savefig("FigureS5",patchwork::wrap_plots(panels,ncol=2)+patchwork::plot_annotation(tag_levels="A"),9.5,10.1)
  inventory<-bind_rows(figures)
  csv_out(inventory,cfg,"figures")
  inventory
}

# 12. Aggregate tables
export_table <- function(x, empty = "Not available in the saved analysis") {
  if (is.data.frame(x) && nrow(x) && ncol(x)) return(x)
  data.frame(Status = empty, check.names = FALSE)
}
# These workbooks are text and numbers only. Declare the used cell range and
# omit empty drawing relationships for readers that follow all sheet links.
plain_sheet <- function(wb, i, last_row, last_col) {
  links <- wb$worksheets_rels[[i]]
  wb$worksheets_rels[[i]] <- links[!grepl("/drawings/", links, fixed=TRUE)]
  wb$worksheets[[i]]$dimension <- sprintf('<dimension ref="A1:%s%d"/>',
    openxlsx::int2col(last_col), last_row)
  invisible(NULL)
}
export_workbook <- function(tables, path, cfg) {
  wb <- openxlsx::createWorkbook(creator = "")
  hs <- openxlsx::createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold", fgFill = "#EAF0F4",
    fontColour = "#243746", wrapText = TRUE, valign = "center", border = "bottom", borderColour = "#9DAFBA")
  ts <- openxlsx::createStyle(fontName = "Arial", fontSize = 12, textDecoration = "bold", fontColour = "#243746")
  bs <- openxlsx::createStyle(fontName = "Arial", fontSize = 10, valign = "top", numFmt = "0.000000")
  used <- character()
  for (name in names(tables)) {
    x <- export_table(tables[[name]])
    sheet <- substr(gsub("[^A-Za-z0-9_]", "_", name), 1L, 31L)
    if (sheet %in% used) sheet <- paste0(substr(sheet, 1L, 26L), "_", length(used) + 1L)
    used <- c(used, sheet); openxlsx::addWorksheet(wb, sheet, gridLines = FALSE)
    title <- paste0(name, " | v", cfg$version, " | ", cfg$profile)
    if (!identical(cfg$profile, "study")) title <- paste0("TEST - NOT FOR STUDY INFERENCE | ", title)
    openxlsx::writeData(wb, sheet, title, startRow = 1L, colNames = FALSE)
    openxlsx::addStyle(wb, sheet, ts, rows = 1L, cols = 1L)
    openxlsx::writeData(wb, sheet, x, startRow = 3L, withFilter = TRUE, headerStyle = hs, keepNA = FALSE)
    openxlsx::addStyle(wb, sheet, bs, rows = seq_len(nrow(x)) + 3L, cols = seq_len(ncol(x)), gridExpand = TRUE)
    openxlsx::setRowHeights(wb, sheet, 3L, heights = 32)
    openxlsx::setColWidths(wb, sheet, seq_len(ncol(x)), widths = pmin(45, pmax(14, nchar(names(x)) + 3)))
    openxlsx::freezePane(wb, sheet, firstActiveRow = 4L, firstActiveCol = 2L)
    openxlsx::pageSetup(wb, sheet, orientation = "landscape", fitToWidth = 1, fitToHeight = 0)
    plain_sheet(wb, length(used), nrow(x)+3L, ncol(x))
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  path
}

finalist_bins <- function(cfg,dev,s){
  short<-subset(s$selection_audit,within_auc_band)
  train<-apply_preprocessor(dev,fit_preprocessor(dev,cfg))
  bind_rows(lapply(seq_len(nrow(short)),function(i){
    g<-short[i,]
    m<-fit_score(train,head(s$ranking$variable,g$k),g$recipe,g$balance,cfg,cfg$seed+6000L)
    cbind(id=g$id,recipe=g$recipe,balance=g$balance,AUC=g$AUC,Brier=g$Brier,m$score_table)
  }))
}
comparator_metrics<-function(cfg,pp){
  res<-list()
  for(co in unique(pp$cohort))for(m in c("LR1","LR2")){
    z<-pp[pp$cohort==co & pp$model==m,]
    res[[length(res)+1L]]<-calibration_summary(z,cfg,cfg$seed+240000L+match(co,unique(pp$cohort)),
      "Conditional on fixed predictions")
  }
  bind_rows(res)
}

score_reconstruction<-function(input,fit) {
  sm<-fit$score_model
  b<-sm$percent_mapping
  sums<-list(); compact<-list()
  for(v in sm$variables){
    z<-sm$score_table[sm$score_table$variable==v,]
    cuts<-sm$bins[[v]]$cuts
    if(sm$bins[[v]]$kind=="numeric"){
      keep<-c(diff(z$points)!=0,TRUE)
      compact[[v]]<-data.frame(variable=v,upper=c(cuts,Inf)[keep],points=z$points[keep])
    }
  }
  for(co in names(input$cohorts)){
    d<-apply_preprocessor(input$cohorts[[co]],fit$preprocess)
    reference<-score_values(sm,d,"percent")
    t<-numeric(nrow(d))
    for(v in sm$variables){
      z<-compact[[v]]
      if(!is.null(z)){
        t<-t+z$points[1L+findInterval(d[[v]],head(z$upper,-1L),left.open=TRUE)]
      }else{
        z<-sm$score_table[sm$score_table$variable==v,]
        t<-t+z$points[match(as.character(apply_bin(d[[v]],sm$bins[[v]])),z$level)]
      }
    }
    stopifnot(all(t==reference))
    p<-score_fitted_value(sm,reference);p1<-plogis(b[1]+b[2]*t)
    p2<-plogis(round(b[1],6)+round(b[2],6)*t)
    sums[[co]]<-data.frame(cohort=co,n=nrow(d),different_totals=sum(t!=reference),
      max_abs_full=max(abs(p-p1)),max_abs_six_decimals=max(abs(p-p2)))
  }
  list(mapping_check=bind_rows(sums),numeric_lookup=bind_rows(compact))
}
step12_main<-function(cfg){
  get_stage<-function(i)read_state(cfg,sprintf("%02d",i))
  input<-get_stage(2);base<-get_stage(3);s<-get_stage(5);fin<-get_stage(6)
  oof<-get_stage(7);ext<-get_stage(8);h<-get_stage(9);lln<-get_stage(10)
  p<-bind_rows(list(fin$predictions,oof$primary_predictions,ext$predictions,h$hospital_predictions))
  combine<-function(v)bind_rows(list(fin[[v]],oof[[v]],ext[[v]],h[[paste0("hospital_",v)]]))
  groups<-subset(p,model=="AS")
  by_event<-bind_rows(lapply(split(groups,list(groups$cohort,groups$y)),function(z){
    data.frame(cohort=z$cohort[1],outcome=z$y[1],n=nrow(z),
               q25=unname(quantile(z$score,.25)),median=median(z$score),q75=unname(quantile(z$score,.75)))
  }))
  extras<-c(score_reconstruction(input,fin$bundle),list(
    finalist_bins=finalist_bins(cfg,input$cohorts$development,s),comparator_calibration=comparator_metrics(cfg,p),
    hospital_flow=input$hospital_flow,score_distribution=by_event,id_overlap=data.frame(shared_ID_strings=length(intersect(
      input$cohorts$development$id,input$cohorts$community$id)))))
  for(nm in names(extras))csv_out(extras[[nm]],cfg,nm)
  tabs<-c(list(baseline=base$baseline,score=fin$score_table,performance=combine("performance"),
    comparisons=combine("comparisons"),updates=h$recalibration_performance,update_parameters=h$update_parameters,
    update_comparisons=h$update_comparisons,missingness=input$cleaned_missingness,
    followup=base$followup,parsimony=s$parsimony,ranking=get_stage(4)$ranking,grid=s$selection_audit,
    outer_bins=oof$fold_points,validation_repeats=oof$repeat_metrics,
    score_comparisons=combine("score_comparisons"),calibration=h$calibration_metrics,
    lln_counts=lln$endpoint_agreement,lln_frozen=lln$frozen_performance,lln_refit=lln$refit$performance),extras)
  export_workbook(tabs,file.path(cfg$output_dir,"tables.xlsx"),cfg)
  writeLines(capture.output(sessionInfo()),file.path(cfg$output_dir,"sessionInfo.txt"))
  names(tabs)
}

# Illustrative, independent simulations for exercising the file interface.
# The simulated LLN is a numerical placeholder and has no clinical interpretation.
make_example<-function(folder){
  dir.create(folder,showWarnings=FALSE,recursive=TRUE)
  stopifnot(!length(list.files(folder,all.files=TRUE,no..=TRUE)))
  set_seed(1357L)
  save_book<-function(i,z){
    wb<-openxlsx::createWorkbook(creator = "")
    if(is.data.frame(z))z<-list(Sheet1=z)
    for(j in seq_along(z)){
      openxlsx::addWorksheet(wb,names(z)[j])
      openxlsx::writeData(wb,j,z[[j]])
      plain_sheet(wb,j,nrow(z[[j]])+1L,ncol(z[[j]]))
    }
    openxlsx::saveWorkbook(wb,file.path(folder,sprintf("%02d.example.xlsx",i)))
  }
  aux<-list()
  simulate_cohort<-function(i,n){
    age<-sample(32:83,n,TRUE);sex<-rbinom(n,1,.48)
    ht<-sample(150:185,n,TRUE);wt<-sample(50:90,n,TRUE)
    a<-runif(n,.70,.88);b<-runif(n,25,82);c<-runif(n,30,125)
    f<-round(runif(n,64,121));years<-sample(1:4,n,TRUE)
    end<-round(.735+.48*(a-.77)+.0008*(b-51)+.0004*(c-72)+rnorm(n,0,.049),5)
    lower<-runif(n,.64,.72);y<-as.integer(end<.70);id<-sprintf("sim%d_%04d",i,seq_len(n))
    primary<-data.frame(ID=id,PRISm=as.integer(f<80),gender=sex,Smoking_status=sample(0:2,n,TRUE),
      age=age,weight=wt,height=ht,FEV1.pp=f,`FEV1/FVC`=a,PEF.pp=runif(n,50,130),MEF75.pp=c,
      MMEF.pp=runif(n,20,64),MEF50.pp=b,MEF25.pp=runif(n,20,64),type=y,time=years,check.names=FALSE)
    if(i<=3)aux[[i]]<<-data.frame(dataset=c("01 Hospital validation","02 Development","03 Community validation")[i],
      cohort=c("hospital","community_dev","community_ext")[i],id=id,gender_raw=sex,gender_gli=ifelse(sex==1,1,2),
      height_cm=ht,baseline_age=age,outcome_time_year=years,outcome_age=age+years,gli_ethnicity="simulation",
      baseline_FEV1_FVC=a,outcome_FEV1_FVC=end,outcome_FEV1_FVC_LLN=lower,fixed_070_AFO=y,
      fixed_070_AFO_recomputed=y,GLI_LLN_AFO=as.integer(end<lower),baseline_fixed_070_AFO=0L)
    primary
  }
  h<-simulate_cohort(1,300);d<-simulate_cohort(2,600);e<-simulate_cohort(3,250)
  d$MEF50.pp[1]<-NA_real_
  save_book(1,h);save_book(2,d);save_book(3,e);save_book(4,list(Patient_Level=do.call(rbind,aux)))
  save_book(5,list(without=h[1:180,],with=h[181:300,]))
  a<-simulate_cohort(4,42);a$type<-1L;a$time<-NULL
  save_book(6,list(eligible=a))
  # Synthetic origin assignments are generated independently of the scores.
  key <- data.frame(workbook_sha256=hash_file(file.path(folder,"06.example.xlsx")),
                    sheet=1L, sheet_row=seq_len(nrow(a))+1L,
                    cohort=rep(c("development","community"),length.out=nrow(a)))
  write.csv(key,file.path(folder,"sources.csv"),row.names=FALSE)
  visit1<-h[c("ID","FEV1/FVC","MEF50.pp","MEF75.pp")]
  visit1$test_time<-as.Date("2010-01-01")
  visit2<-visit1
  visit2$test_time<-visit1$test_time+365*h$time
  visit2[["FEV1/FVC"]]<-aux[[1]]$outcome_FEV1_FVC
  save_book(7,rbind(visit1,visit2))
  invisible(folder)
}

run_analysis<-function(data_dir,output_dir,flow=NULL,demo=FALSE) {
  cfg<-project_config(data_dir,output_dir,demo)
  cfg$flow<-flow
  for(i in 2:12){
    stage<-sprintf("%02d",i)
    run_stage(cfg,stage,get(paste0("step",stage,"_main"),mode="function"))
    if(i==2L)cfg<-set_imputation_mode(cfg)
  }
  invisible(cfg)
}
set_imputation_mode<-function(cfg){
  groups<-read_state(cfg,"02")$cohorts
  cfg$multi_target<-any(vapply(groups,function(d)anyNA(d[setdiff(cfg$candidates,"MEF50_pp")]),logical(1)))
  cfg
}
if(sys.nframe()==0L) {
  argv<-commandArgs(trailingOnly=TRUE)
  if(length(argv)==2L && argv[1]=="--example"){
    make_example(argv[2])
  }else{
    demo<-length(argv)>0 && argv[1]=="--demo"
    if(demo)argv<-argv[-1]
    if(!length(argv)%in%2:3)stop("Usage: Rscript analysis.R [--demo] input_dir output_dir [flow.csv]")
    run_analysis(argv[1],argv[2],if(length(argv)==3)argv[3] else NULL,demo)
  }
}
