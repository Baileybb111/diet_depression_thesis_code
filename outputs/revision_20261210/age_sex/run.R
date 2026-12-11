# Run from project root. Retain only aggregate estimates.
dest <- "outputs/revision_20261210/age_sex"
out <- tempfile(); dir.create(out)
d <- readRDS("01_data/processed/publication_ready_hidden_risk_data.rds")
g <- factor(ifelse(d$bmi<25,ifelse(d$whtr<.5,"NC","CA"),ifelse(d$whtr<.5,"BA","CO")),levels=c("NC","CA","BA","CO"))
source("outputs/revision_20261210/mets_checked/prepare.R")
imp <- readRDS("04_outputs/todo_20260726_locked/covariate_imputation_MICE_m20_with_labour.rds")
stopifnot(imp$m==20,identical(imp$data$age,d$age),isTRUE(all.equal(as.numeric(scale(d$bmi)),as.numeric(imp$data$bmi_z))),sum(!is.na(new))==5691)
site <- fread("/Users/apple/Desktop/论文新增内容/补全ukbb/f.54.2.0.csv")[[1]]
stopifnot(length(site)==length(raw_ids),!anyNA(site[j]))
base <- data.frame(g,site=factor(site[j]),HTN=as.integer(bp),T2DM=as.integer(glucose),MetS=new,
 VAT=log(ifelse(d$mri_vat>0,d$mri_vat,NA)),ASAT=log(ifelse(d$mri_asat>0,d$mri_asat,NA)))
# Fixed knots common to all subgroups and imputations.
knots4 <- as.numeric(quantile(d$age,c(.05,.35,.65,.95)))
basis <- splines::ns(d$age,knots=knots4[2:3],Boundary.knots=knots4[c(1,4)])
base[paste0("s",1:3)] <- as.data.frame(basis)
estim <- list(); interaction <- list()
for(i in seq_len(imp$m)){
 x <- cbind(base,mice::complete(imp,i)); x$IPAQ<-factor(round(x$pa_num),levels=0:2)
 x$HDS<-x$hds_z; x$UDS<-x$uds_z
 for(y in c("MetS","HTN","T2DM","HDS","UDS","VAT","ASAT")){
 bin <- y %in% c("MetS","HTN","T2DM")
 cov <- c("smoking","income","education","sleep","IPAQ",switch(y,HDS="UDS",UDS="HDS",VAT="site",ASAT="site",NULL))
 for(model in c("linear","spline","Female","Male","interaction")){
  sub <- if(model %in% c("Female","Male")) x[x$sex==model,] else x
  terms <- c(if(model=="interaction") "g*sex" else "g",if(model %in% c("linear","spline")) "sex",if(model=="linear") "age" else paste0("s",1:3),cov)
  f<-reformulate(terms,response=y)
  fit<-if(bin) glm(f,data=sub,family=binomial()) else lm(f,data=sub)
  b<-coef(fit); V<-vcov(fit)
  stopifnot(all(is.finite(b)),!bin || fit$converged,nobs(fit)==sum(!is.na(sub[[y]])))
  if(model=="interaction"){
    ids<-grep("^g.*:sex",names(b));stopifnot(length(ids)==3)
    interaction[[y]][[i]]<-list(b=b[ids],V=V[ids,ids])
  } else for(pair in c("CA/NC","BA/NC","CO/NC","CA/BA")){
    ab<-strsplit(pair,"/")[[1]]; w<-b*0; w[paste0("g",ab[1])]<-1
    if(ab[2]!="NC") w[paste0("g",ab[2])]<- -1
    estim[[length(estim)+1L]]<-data.frame(y,model,pair,n=nobs(fit),k=length(b),q=sum(w*b),u=drop(t(w)%*%V%*%w))
  }
 }
 }
 cat("completed imputation",i,"\n")
}
e<-do.call(rbind,estim)
res<-do.call(rbind,lapply(split(e,list(e$y,e$model,e$pair)),function(h){
 p<-mice::pool.scalar(h$q,h$u,n=h$n[1],k=h$k[1]);v<-p$qbar+c(0,-1,1)*qt(.975,p$df)*sqrt(p$t)
 if(!h$y[1] %in% c("HDS","UDS")) v<-exp(v)
 data.frame(h[1,c("y","model","pair","n")],estimate=v[1],lower=v[2],upper=v[3])
}))
# Large-sample joint Wald test using the full Rubin covariance.
tests<-do.call(rbind,lapply(names(interaction),function(y){
 a<-interaction[[y]];Q<-sapply(a,"[[","b"); U<-Reduce("+",lapply(a,"[[","V"))/imp$m
 Tmat<-U+(1+1/imp$m)*cov(t(Q)); b<-rowMeans(Q); W<-drop(t(b)%*%solve(Tmat,b))
 data.frame(outcome=y,df=3,W,p=pchisq(W,3,lower.tail=FALSE))
}))
tests$p_Holm<-p.adjust(tests$p,"holm")
write.csv(tests,file.path(dest,"interaction.csv"),row.names=FALSE)
write.csv(res,file.path(dest,"estimates.csv"),row.names=FALSE)
print(tests);print(knots4)
