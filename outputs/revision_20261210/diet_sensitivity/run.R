# Run from project root. Research inputs stay local.
dest <- "outputs/revision_20261210/diet_sensitivity"
out <- tempfile();dir.create(out)
d <- readRDS("01_data/processed/publication_ready_hidden_risk_data.rds")
g <- factor(ifelse(d$bmi<25,ifelse(d$whtr<.5,"NC","CA"),ifelse(d$whtr<.5,"BA","CO")),levels=c("NC","CA","BA","CO"))
source("outputs/revision_20261210/mets_checked/prepare.R")
imp <- readRDS("04_outputs/todo_20260726_locked/covariate_imputation_MICE_m20_with_labour.rds")
stopifnot(imp$m==20,identical(imp$data$age,d$age),isTRUE(all.equal(as.numeric(scale(d$bmi)),as.numeric(imp$data$bmi_z))))
field <- function(id,a=0){
 name <- paste("f",id,2,a,sep=".")
 v <- fread(file.path(extra,paste0(name,".csv")))
 stopifnot(identical(names(v),name),nrow(v)==length(raw_ids))
 v[[1]][j]
}
act <- sapply(0:4,function(a)field(6164,a))
valid <- rowSums(is.element(act,c(-7,1:5)) |> matrix(nrow=nrow(act)))>0
x0 <- data.frame(g)
for(k in 1:3){
 participated <- ifelse(valid,has(act,k),NA)
 x0[[paste0("activity",k)]] <- as.integer(participated)
 for(measure in c("freq","duration")){
  ids <- if(measure=="freq") c(971,3637,991) else c(981,3647,1001)
  v<-field(ids[k]);x0[[paste0(measure,k)]]<-factor(ifelse(participated,ifelse(v>0,v,NA),0))
 }
}
v <- field(1558)
x0$alcohol <- factor(ifelse(v %in% 1:6,v,NA))
e <- fread(file.path(extra,"ukb_26002_with_eid.tab"))
stopifnot(!anyNA(e[[1]]),!anyDuplicated(e[[1]]),identical(names(e)[-1],paste0("f.26002.",0:4,".0")))
ev <- as.matrix(e[match(d$id,e[[1]]),-1,with=FALSE]);ev[!is.finite(ev)|ev<=0]<-NA
x0$energy <- rowMeans(ev,na.rm=TRUE)/1000
base_ok <- complete.cases(x0[,c("activity1","activity2","activity3","alcohol")])
energy_ok <- base_ok & is.finite(x0$energy)
knownmed <- rowSums(!is.na(q) & (q>0|q== -7),na.rm=TRUE)>0
no_med <- knownmed & !lipid & !anti & !has(q,2)
masks <- list(reference=rep(TRUE,nrow(d)),matched_lifestyle=base_ok,lifestyle=base_ok,
 matched_energy=energy_ok,with_energy=energy_ok,
 no_reported_diabetes=base_ok & d$f.2443.2.0 %in% 0,
 no_HTN=base_ok & bp %in% FALSE,no_medication=base_ok & no_med,
 frequency=complete.cases(x0[,c("freq1","freq2","freq3","alcohol")]),
 duration=complete.cases(x0[,c("duration1","duration2","duration3","alcohol")]))
activity <- paste0("activity",1:3)
extras <- list(reference="IPAQ",matched_lifestyle="IPAQ",lifestyle=c(activity,"alcohol"),
 matched_energy=c(activity,"alcohol"),with_energy=c(activity,"alcohol","energy"),
 no_reported_diabetes=c(activity,"alcohol"),no_HTN=c(activity,"alcohol"),no_medication=c(activity,"alcohol"),
 frequency=c(paste0("freq",1:3),"alcohol"),duration=c(paste0("duration",1:3),"alcohol"))
pieces <- list()
for(i in seq_len(imp$m)){
 x<-cbind(x0,mice::complete(imp,i));x$IPAQ<-factor(round(x$pa_num))
 for(s in names(masks)) for(y in c("hds_z","uds_z")){
  other <- if(y=="hds_z") "uds_z" else "hds_z"
  f<-reformulate(c("g",other,"age","sex","smoking","income","education","sleep",extras[[s]]),response=y)
  fit<-lm(f,data=x[masks[[s]],]);b<-coef(fit);V<-vcov(fit)
  stopifnot(all(is.finite(b)),nobs(fit)==sum(masks[[s]]))
  for(pair in c("CA/BA","CA/NC","BA/NC","CO/NC")){
   ab<-strsplit(pair,"/")[[1]];w<-b*0;w[paste0("g",ab[1])]<-1
   if(ab[2]!="NC")w[paste0("g",ab[2])]<- -1
   pieces[[length(pieces)+1L]]<-data.frame(s,y,pair,n=nobs(fit),k=length(b),q=sum(w*b),u=drop(t(w)%*%V%*%w))
  }
 }
}
z<-do.call(rbind,pieces)
res<-do.call(rbind,lapply(split(z,list(z$s,z$y,z$pair)),function(h){
 stopifnot(nrow(h)==20)
 p<-mice::pool.scalar(h$q,h$u,n=h$n[1],k=h$k[1]);w<-qt(.975,p$df)*sqrt(p$t)
 data.frame(h[1,c("s","y","pair","n")],beta=p$qbar,lower=p$qbar-w,upper=p$qbar+w)
}))
write.csv(res,file.path(dest,"diet_contrasts.csv"),row.names=FALSE)
print(subset(res,pair=="CA/BA"),row.names=FALSE)
