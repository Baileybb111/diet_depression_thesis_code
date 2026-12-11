# Run from project root. Use a common paired MRI sample for the fat comparisons.
dest <- "outputs/revision_20261210/mri_overlap"
out <- tempfile(); dir.create(out)
d <- readRDS("01_data/processed/publication_ready_hidden_risk_data.rds")
g <- factor(ifelse(d$bmi<25,ifelse(d$whtr<.5,"NC","CA"),ifelse(d$whtr<.5,"BA","CO")),levels=c("NC","CA","BA","CO"))
source("outputs/revision_20261210/mets_checked/prepare.R")
imp <- readRDS("04_outputs/todo_20260726_locked/covariate_imputation_MICE_m20_with_labour.rds")
stopifnot(imp$m==20, identical(d$age,imp$data$age), isTRUE(all.equal(as.numeric(scale(d$bmi)),as.numeric(imp$data$bmi_z))))
site <- fread("/Users/apple/Desktop/论文新增内容/补全ukbb/f.54.2.0.csv")[[1]]
keep <- which(is.finite(d$mri_vat)&d$mri_vat>0&is.finite(d$mri_asat)&d$mri_asat>0)
stopifnot(length(keep)==24190,length(site)==length(raw_ids),!anyNA(site[j][keep]))
base <- data.frame(g, site=factor(site[j]), HTN=as.integer(bp),T2DM=as.integer(glucose),MetS=new,
 VAT=d$mri_vat,ASAT=d$mri_asat,height=d$shen_gao/100)[keep,]
stopifnot(all(is.finite(base$height)&base$height>0))
base$ratio <- base$VAT/base$ASAT
base$VAT_h2 <- base$VAT/base$height^2
base$ASAT_h2 <- base$ASAT/base$height^2
fat <- c("VAT","ASAT","ratio","VAT_h2","ASAT_h2")
clinical <- c("HTN","T2DM","MetS")
descriptive <- list()
for(k in levels(g)) for(y in c(fat,clinical)){
 v<-na.omit(base[[y]][base$g==k])
 descriptive[[length(descriptive)+1L]]<-data.frame(group=k,outcome=y,n=length(v),events=if(y %in% clinical)sum(v) else NA,median=median(v),q1=quantile(v,.25),q3=quantile(v,.75))
}
write.csv(do.call(rbind,descriptive),file.path(dest,"sample_summary.csv"),row.names=FALSE)
rows<-list()
covars<-c("g","age","sex","site","smoking","income","education","sleep","IPAQ")
for(i in seq_len(imp$m)){
 x<-cbind(base,mice::complete(imp,i)[keep,])
 x$IPAQ<-factor(round(x$pa_num),levels=0:2)
 for(y in c(fat,clinical)){
  binary<-y %in% clinical
  sample<-x[!is.na(x[[y]]),]
  for(model in if(binary)c("base","plus_fat") else "base"){
   f<-reformulate(c(covars,if(model=="plus_fat")c("log(VAT)","log(ASAT)")),response=if(binary)y else paste0("log(",y,")"))
   fit<-if(binary)glm(f,data=sample,family=binomial()) else lm(f,data=sample)
   stopifnot(nobs(fit)==nrow(sample),!binary || fit$converged)
   b<-coef(fit);V<-vcov(fit); stopifnot(all(is.finite(b)))
   for(pair in c("CA/BA","CA/NC","BA/NC","CO/NC")){
    ab<-strsplit(pair,"/")[[1]];w<-0*b;w[paste0("g",ab[1])]<-1
    if(ab[2]!="NC")w[paste0("g",ab[2])]<- -1
    rows[[length(rows)+1L]]<-data.frame(y,model,pair,n=nobs(fit),k=length(b),q=sum(w*b),u=drop(t(w)%*%V%*%w))
   }
  }
 }
}
z<-do.call(rbind,rows)
res<-do.call(rbind,lapply(split(z,interaction(z$y,z$model,z$pair,drop=TRUE)),function(h){
 stopifnot(nrow(h)==20,length(unique(h$n))==1)
 p<-mice::pool.scalar(h$q,h$u,n=h$n[1],k=h$k[1]); w<-qt(.975,p$df)*sqrt(p$t)
 data.frame(h[1,c("y","model","pair","n")],estimate=exp(p$qbar),lower=exp(p$qbar-w),upper=exp(p$qbar+w))
}))
write.csv(res,file.path(dest,"estimates.csv"),row.names=FALSE)
fig<-subset(res,y %in% c("VAT","ASAT","ratio") & pair %in% c("CA/BA","CA/NC"))
fig<-fig[order(match(fig$pair,c("CA/NC","CA/BA")),match(fig$y,c("VAT","ASAT","ratio"))),]
pdf(file.path(dest,"MRI_fat_contrasts.pdf"),width=7,height=4)
par(mar=c(4,9,2,1)); yy<-rev(seq_len(nrow(fig)))
plot(fig$estimate,yy,log="x",xlim=range(c(1,fig$lower,fig$upper)) * c(.95,1.05),ylim=c(.6,6.4),yaxt="n",ylab="",xlab="Adjusted geometric mean ratio (95% CI)",pch=19)
axis(2,at=yy,labels=paste(fig$pair,fig$y),las=1);abline(v=1,lty=2);segments(fig$lower,yy,fig$upper,yy)
dev.off()
print(subset(res,pair=="CA/BA"),row.names=FALSE)
