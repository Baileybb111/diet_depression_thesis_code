# Isolate the definition change with the manuscript's original adjustment set.
out <- "outputs/revision_20261210/mets_expanded"
d <- readRDS("01_data/processed/publication_ready_hidden_risk_data.rds")
imp <- readRDS("04_outputs/todo_20260726_locked/covariate_imputation_MICE_m20_with_labour.rds")
stopifnot(imp$m == 20, identical(as.numeric(d$age),as.numeric(imp$data$age)),
          isTRUE(all.equal(as.numeric(scale(d$bmi)),as.numeric(imp$data$bmi_z))))
g <- factor(ifelse(d$bmi<25,ifelse(d$whtr<0.5,"NC","CA"),ifelse(d$whtr<0.5,"BA","CO")),levels=c("NC","CA","BA","CO"))
source("outputs/revision_20261210/mets_checked/prepare.R")
components <- cbind(bp, glucose, tg, hdl)
positive <- rowSums(components, na.rm=TRUE)
unknown <- rowSums(is.na(components))
expanded <- ifelse(positive >= 2, 1, ifelse(positive + unknown < 2, 0, NA))
stopifnot(all(expanded[!is.na(new)] == new[!is.na(new)]), sum(!is.na(expanded)) == 15452)
sets <- list(complete=new, expanded=expanded)
coverage <- do.call(rbind,lapply(levels(g), function(group) {
 idx <- g == group
 data.frame(group,total=sum(idx),complete=sum(idx & !is.na(new)),
            expanded=sum(idx & !is.na(expanded)),cases=sum(expanded[idx],na.rm=TRUE))
}))
write.csv(coverage,file.path(out,"coverage.csv"),row.names=FALSE)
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
write.csv(ans,file.path(out,"mets_adjusted.csv"),row.names=FALSE)
print(subset(ans,contrast=="CA/BA"))
