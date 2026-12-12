# Isolate the definition change with the manuscript's original adjustment set.
out <- tempfile(); dir.create(out)
dest <- "outputs/revision_20261210/definitions"
d <- readRDS("01_data/processed/publication_ready_hidden_risk_data.rds")
imp <- readRDS("04_outputs/todo_20260726_locked/covariate_imputation_MICE_m20_with_labour.rds")
stopifnot(imp$m == 20, identical(as.numeric(d$age),as.numeric(imp$data$age)),
          isTRUE(all.equal(as.numeric(scale(d$bmi)),as.numeric(imp$data$bmi_z))))
g <- factor(ifelse(d$bmi<25,ifelse(d$whtr<0.5,"NC","CA"),ifelse(d$whtr<0.5,"BA","CO")),levels=c("NC","CA","BA","CO"))
source("outputs/revision_20261210/mets_checked/prepare.R")
under <- d$bmi < 18.5
stopifnot(!anyNA(under))
write.csv(as.data.frame(table(group=g,underweight=under)),file.path(dest,"underweight.csv"),row.names=FALSE)
sets <- list(BP=as.integer(bp),Diabetes=as.integer(glucose),MetS=new)
sets <- c(sets,setNames(lapply(sets,function(y) ifelse(under,NA,y)),paste0(names(sets),"_excluded")))
visit <- fread("/Users/apple/Desktop/论文新增内容/补全ukbb/f.53.2.0.csv")[[1]]
stopifnot(length(visit)==length(raw_ids), !anyNA(visit[j]))
keys <- tempfile(); flags_path <- tempfile()
write.csv(data.frame(id=d$id,visit=as.Date(visit[j])),keys,row.names=FALSE)
stopifnot(system2("python3",c(file.path(dest,"subtype.py"),keys,
 flags_path))==0)
flags <- fread(flags_path); unlink(c(keys,flags_path))
pos <- match(d$id,flags$id)
e11 <- !is.na(pos) & flags$e11[pos]==1
other <- !is.na(pos) & flags$other[pos]==1
write.csv(as.data.frame(table(broad=glucose,e11=e11,other=other,useNA="ifany")),file.path(dest,"subtype_counts.csv"),row.names=FALSE)
# Population comparison for recorded E11, excluding E10 and gestational-history flags.
# People without E11 are controls for this hospital-record endpoint.
sets$Hospital_E11 <- ifelse(other,NA,as.integer(e11))
results <- list()
for (i in seq_len(imp$m)) {
 x <- mice::complete(imp,i)
 x$g <- g
 x$IPAQ <- factor(round(x$pa_num),levels=0:2)
 for (s in names(sets)) {
  x$y <- sets[[s]]
  fit <- glm(y~g+age+sex+smoking+income+education+sleep+IPAQ,data=x,family=binomial())
  stopifnot(fit$converged,nobs(fit)==sum(!is.na(x$y)))
  b <- coef(fit); V <- vcov(fit)
  for (pair in list(c("CA","NC"),c("BA","NC"),c("CO","NC"),c("CA","BA"))) {
   k <- setNames(numeric(length(b)),names(b)); k[paste0("g",pair[1])] <- 1
   if (pair[2]!="NC") k[paste0("g",pair[2])] <- -1
   results[[length(results)+1L]] <- data.frame(s,contrast=paste(pair,collapse="/"),n=nobs(fit),events=sum(x$y,na.rm=TRUE),q=sum(k*b),u=drop(t(k)%*%V%*%k))
  }
 }
}
z <- do.call(rbind,results)
ans <- do.call(rbind,lapply(split(z,list(z$s,z$contrast)),function(h){
 p <- mice::pool.scalar(h$q,h$u,n=h$n[1],k=length(b))
 w <- qt(.975,p$df)*sqrt(p$t)
 data.frame(h[1,c("s","contrast","n","events")],OR=exp(p$qbar),lo=exp(p$qbar-w),hi=exp(p$qbar+w))
}))
write.csv(ans,file.path(dest,"clinical_outcomes.csv"),row.names=FALSE)
print(subset(ans,contrast=="CA/BA"))
