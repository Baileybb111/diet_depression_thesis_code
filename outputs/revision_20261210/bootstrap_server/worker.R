library(quantreg)
task <- as.integer(Sys.getenv("SGE_TASK_ID","1"))
Y <- readRDS("Y.rds")
X <- lapply(sprintf("X%02d.rds",1:20),readRDS)
for(b in ((task-1L)*50L+seq_len(50L))){
 dest<-sprintf("draws/%05d.rds",b)
 if(file.exists(dest)) next
 i <- (b-1L)%%20L+1L
 set.seed(20260727L+b)
 idx<-sample.int(nrow(Y),replace=TRUE)
 xx<-X[[i]][idx,,drop=FALSE]
 fit<-array(NA_real_,c(2,5,4),dimnames=list(c("hds_z","uds_z"),c(".10",".25",".50",".75",".90"),colnames(Y)))
 for(k in 1:4)for(t in 1:5){
  v<-quantreg::rq.fit.fnb(xx,Y[idx,k],tau=c(.1,.25,.5,.75,.9)[t])$coefficients
  fit[,t,k]<-v[match(dimnames(fit)[[1]],colnames(xx))]
 }
 stopifnot(all(is.finite(fit)))
 saveRDS(fit,paste0(dest,".tmp"));stopifnot(file.rename(paste0(dest,".tmp"),dest))
}
