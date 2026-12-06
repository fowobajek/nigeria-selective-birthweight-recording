#!/usr/bin/env Rscript
script<-sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]);source(Sys.getenv("DHS_SAP_COMMON",file.path(dirname(script),"common.R")))
bw_features<-c("maternal_age","birth_order","sex","multiple","urban","wealth","education","hhsize","birth_interval","firstborn","facility","caesarean","anc_visits")
prepare_birthweight<-function(cfg){
 data.table::rbindlist(lapply(cfg$years,function(y){
  vars<-c(design_vars("v"),"v008","v011","v190","v106","b3","b19","b4","b0","bord","m19","m19a","b11","m15","m17","m18","m14",household_fields("v"),woman_fields)
  r<-raw_read(cfg,y,"KR",vars,setdiff(vars,"b19"));d<-add_woman(add_household(make_design_fields(r,y,"v"),r,"v"),r)
  if (y == 2008L) {
    # FR222, Appendix B: each state (including FCT) is stratified by residence.
    # Work on the full KR frame before selecting eligible births or observed weights.
    state_code <- num(r$sstate)
    residence_code <- num(r$v025)
    if (anyNA(state_code) || !all(residence_code %in% 1:2)) {
      stop("Incomplete state or residence in the 2008 sampling frame.")
    }
    d$stratum <- paste(y, state_code, residence_code, sep = ":")
    check_design(d)
    if (data.table::uniqueN(state_code) != 37L || data.table::uniqueN(d$stratum) != 74L) {
      stop("Expected all 74 state-by-residence strata in the 2008 KR frame.")
    }
  }
  d$months<-if("b19"%in%names(r))num(r$b19)else num(r$v008)-num(r$b3)
  d$eligible<-d$months>=0&d$months<24;d$grams<-num(r$m19);d$record_source<-num(r$m19a)
  d$recorded<-as.numeric(is.finite(d$grams)&d$grams>0&d$grams<9000)
  d$lbw<-ifelse(d$recorded==1,as.numeric(d$grams<2500),NA_real_)
  d$plausible<-d$recorded==1&d$grams>=500&d$grams<=6000
  d$maternal_age<-(num(r$b3)-num(r$v011))/12;d$maternal_age[d$maternal_age<10|d$maternal_age>55]<-NA
  d$birth_order<-num(r$bord);d$sex<-ifelse(num(r$b4)%in%1:2,num(r$b4),NA_real_);d$multiple<-as.numeric(num(r$b0)>0)
  d$wealth<-ifelse(num(r$v190)%in%1:5,num(r$v190),NA_real_);d$education<-ifelse(num(r$v106)%in%0:3,num(r$v106),NA_real_)
  d$firstborn<-as.numeric(d$birth_order==1);d$birth_interval<-valid_num(r,"b11",0,240)
  place<-valid_num(r,"m15",11,96);d$facility<-ifelse(place%in%c(21:29,31,32,35:39,41:49),1,ifelse(place%in%c(11,12),0,NA_real_))
  d$caesarean<-valid_num(r,"m17",0,1);d$perceived_size<-valid_num(r,"m18",1,5);d$anc_visits<-valid_num(r,"m14",0,40)
  stage<-ifelse(!(d$eligible%in%TRUE),"Outside 0-23 month window",ifelse(d$recorded==0,"Eligible unrecorded",ifelse(d$record_source==1,"Eligible recorded from card","Eligible other recorded source")))
  write_tab(data.table::data.table(stage)[,.N,by=stage],cfg,paste0("cohort_stages_",y));d
 }))
}
bw_matrix<-function(train,test,include_size=FALSE){
 contract<-fit_encoding(train,c(bw_features,if(include_size)"perceived_size"),c("state","religion","ethnicity","fuel"))
 out<-lapply(list(train,test),function(d){x<-apply_encoding(d,contract);x$maternal_age_squared<-(x$maternal_age/50)^2;as.matrix(x)})
 out
}
bw_nuisance<-function(z,w,include_size=FALSE){
 need("glmnet");pp<-qq<-rep(NA_real_,nrow(z))
 for(k in sort(unique(z$fold))){
  tr<-which(z$fold!=k&w>0);te<-which(z$fold==k);if(!length(te))next
  xx<-bw_matrix(z[tr],z[te],include_size);obs<-which(z$recorded[tr]==1)
  label<-paste0("SAP3:",unique(z$year),":fold",k,":size",include_size)
  rp<-fit_ridge_checked(xx[[1]],z$recorded[tr],w[tr],paste0(label,":recording"))
  ry<-fit_ridge_checked(xx[[1]][obs,,drop=FALSE],z$lbw[tr][obs],w[tr][obs],paste0(label,":outcome"))
  pp[te]<-predict_ridge_checked(rp,xx[[2]])
  qq[te]<-predict_ridge_checked(ry,xx[[2]])
 };if(any(!is.finite(c(pp,qq))))stop("Incomplete cross-fitted nuisance predictions")
 list(pi=pp,q=qq)
}
bw_scores<-function(z,nu,clip=.025,delta=0){
 pi<-pmin(1-clip,pmax(clip,nu$pi));q<-pmin(1-1e-8,pmax(1e-8,nu$q))
 y<-ifelse(z$recorded==1,z$lbw,0)
 if(delta==0)q+z$recorded*(y-q)/pi else z$recorded*y+(1-z$recorded)*plogis(qlogis(q)+delta)
}
bw_estimator<-function(frame,w){
 z<-data.table::copy(frame[eligible%in%TRUE]);ww<-w[frame$eligible%in%TRUE];nu<-bw_nuisance(z,ww)
 aux<-bw_nuisance(z,ww,include_size=TRUE)
 vals<-list(aipw=bw_scores(z,nu),aipw_with_perceived_size=bw_scores(z,aux),aipw_clip01=bw_scores(z,nu,.01),aipw_clip05=bw_scores(z,nu,.05),
  mar_imputation=ifelse(z$recorded==1,z$lbw,nu$q),
  mnar_half=bw_scores(z,nu,delta=-log(2)),mnar_double=bw_scores(z,nu,delta=log(2)),
  lower_bound=ifelse(z$recorded==1,z$lbw,0),upper_bound=ifelse(z$recorded==1,z$lbw,1))
 unlist(lapply(c("national",sort(unique(z$state))),function(s){
  ix<-s=="national"|z$state==s;setNames(vapply(vals,function(v)wm(v[ix],ww[ix]),numeric(1)),paste(s,names(vals),sep=":"))
 }))
}
main<-function(){
 cfg<-cli("03_birthweight_selection");d<-prepare_birthweight(cfg);audit_cohort(d,cfg,c("recorded","lbw"))
 write_tab(d[eligible%in%TRUE,.(n=.N,valid=sum(recorded),q01=quantile(grams[recorded==1],.01,na.rm=TRUE),median=median(grams[recorded==1],na.rm=TRUE),q99=quantile(grams[recorded==1],.99,na.rm=TRUE)),by=year],cfg,"birthweight_units_check")
 write_tab(d[eligible%in%TRUE,.(n=.N),by=.(year,record_source,recorded)],cfg,"recording_source_audit")
 if(cfg$mode=="run"){
  write_tab(direct_table(d,"recorded"),cfg,"recording_prevalence");cc<-direct_table(d,"lbw");write_tab(cc,cfg,"complete_case_lbw")
  alt<-data.table::copy(d);alt[plausible%in%FALSE,lbw:=NA_real_];write_tab(direct_table(alt,"lbw"),cfg,"plausible_range_lbw")
  alt<-data.table::copy(d);alt[record_source!=1|is.na(record_source),lbw:=NA_real_];write_tab(direct_table(alt,"lbw"),cfg,"card_only_lbw")
  alt<-data.table::copy(d);alt$eligible<-alt$eligible&alt$months<12;write_tab(direct_table(alt,"lbw"),cfg,"under12month_lbw")
  for(y in unique(d$year)){
   f<-data.table::copy(d[year==y]);ps<-reuse_psu_folds(f,cfg,paste0("nuisance_folds_",y,".csv"));f$fold<-ps$fold[match(f$psu,ps$psu)]
   write_tab(ps,cfg,paste0("nuisance_folds_",y))
   z<-f[eligible%in%TRUE];nu<-bw_nuisance(z,z$w)
   write_tab(data.frame(probability=c(.001,.01,.05,.5,.95,.99,.999),pi=quantile(nu$pi,c(.001,.01,.05,.5,.95,.99,.999))),cfg,paste0("observation_probability_",y))
   write_tab(data.frame(fraction_clipped=mean(nu$pi<.025|nu$pi>.975),effective_observed_n=sum(z$w*z$recorded/pmin(.975,pmax(.025,nu$pi)))^2/sum((z$w*z$recorded/pmin(.975,pmax(.025,nu$pi)))^2)),cfg,paste0("positivity_",y))
   write_tab(data.frame(year=y,observed_mean_q=wm(nu$q[z$recorded==1],z$w[z$recorded==1]),
     missing_mean_q=wm(nu$q[z$recorded==0],z$w[z$recorded==0]),
     outcome_prediction_min=min(nu$q),outcome_prediction_max=max(nu$q),
     probability_clip_lower=.025,probability_clip_upper=.975),cfg,paste0("nuisance_prediction_summary_",y))
   set.seed(cfg$seed+as.integer(y))
   bt<-boot_estimator(f,bw_estimator,cfg,paste0("selection_estimates_",y),probability_estimands=TRUE)
   a<-bt[grepl(":aipw$",term)];a$state<-sub(":aipw$","",a$term);a$year<-y
   support<-z[,.(n=sum(recorded==1),psus=data.table::uniqueN(psu[recorded==1])),by=state];j<-match(a$state,support$state);a$n<-support$n[j];a$psus<-support$psus[j]
   a[state=="national",c("n","psus"):=list(sum(z$recorded==1),data.table::uniqueN(z$psu[z$recorded==1]))]
   a$outside_probability_range<-a$estimate<0|a$estimate>1
   write_tab(a,cfg,paste0("aipw_state_estimates_",y))
   # Do not silently force invalid AIPW estimates into [0,1].
   a[outside_probability_range==TRUE,estimate:=NA_real_]
   labelled_map(a,cfg,paste0("labelled_adjusted_lbw_",y),y,"Selection-adjusted low birthweight; births in preceding 24 months",population="AIPW target: live births 0–23 months to interviewed women; MAR assumed")
   spatial_fit(a,cfg,paste0("adjusted_lbw_",y),y)
  }
 };write_concept_dag(cfg,"birthweight");finish(cfg)
}
if(Sys.getenv("DHS_SAP_TEST")!="1")main()
