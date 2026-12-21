here <- dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])))
source(file.path(here,"02_moments.R"),encoding="UTF-8")
# ANCOVA using the common age and sex distribution. Centering both variables
# makes the class intercepts the means at the observed mean age and sex mix.
wald_stat <- function(b,V,L) {
  delta <- L%*%b
  S <- L%*%V%*%t(L)
  chi <- drop(crossprod(delta,solve(S,delta)))
  df <- nrow(L)
  c(chi=chi,df=df,p=pchisq(chi,df,lower.tail=FALSE))
}
run_ancova <- function(p,spec){
  tests <- means <- list()
  for(j in 1:3) for(slope in c("common","different")) {
    pr <- p[[j]]
    k <- ncol(pr)
    sex_c <- sex-mean(sex)
    if (slope=="common"){
      X <- cbind(pr,sex_c,age_c)
      group <- c(rep(1,k),0,0)
      cls <- c(seq_len(k),0,0)
      mult <- matrix(1,N,k+2)
    } else {
      X <- cbind(pr,sex_c,pr*age_c)
      group <- c(rep(1,k),0,rep(1,k))
      cls <- c(seq_len(k),0,seq_len(k))
      mult <- cbind(matrix(1,N,k+1),matrix(age_c,N,k))
    }
    colnames(X) <- paste0("x",seq_len(ncol(X)))
    for (which_y in c("m","y")) {
      v <- get(which_y)
      mm <- products(cbind(X,out=v),c(group,0),c(cls,0),cbind(mult,1),list(pr))
      ix <- seq_len(ncol(X))
      e <- list(n=length(ix),xx=mm$map[ix,ix],xy=mm$map[ix,ncol(X)+1],nm=colnames(X))
      f <- tryCatch(score_fit(mm$xx,e),error=function(err)NULL)
      info <- data.frame(spec,domain=domains[j],which_y,slope)
      if(is.null(f)){
        tests[[length(tests)+1]] <- cbind(info,chi=NA,df=k-1,p=NA)
        next
      }
      L <- cbind(-1,diag(k-1),matrix(0,k-1,ncol(X)-k))
      test <- wald_stat(f$b,f$V,L)
      tests[[length(tests)+1L]] <- cbind(info,as.data.frame(t(test)))
      mu <- unname(f$b[1:k])
      se <- sqrt(diag(f$V)[1:k])
      ci <- qt(.975,G-1)*se
      means[[length(means)+1L]] <- data.frame(info,class=1:k,mean=mu,lo=mu-ci,hi=mu+ci)
    }
  }
  tests <- do.call(rbind,tests)
  tests$bh <- ave(tests$p,tests$slope,FUN=function(x)p.adjust(x,"BH",n=6L))
  list(tests=tests,means=do.call(rbind,means))
}
ancovas <- lapply(c("LPA","LCA","LCA4","BCH"),function(spec)run_ancova(get(spec),spec))
anc <- do.call(rbind,lapply(ancovas,"[[","tests"))
anc_means <- do.call(rbind,lapply(ancovas,"[[","means"))
# The six primary comparisons use the same slope choices as Figure 1.
anc$primary <- with(anc, (slope=="different") == (domain=="injury" | (domain=="internet" & which_y=="m")))
anc$primary_bh <- NA_real_
ix <- anc$primary
anc$primary_bh[ix] <- ave(anc$p[ix],anc$spec[ix],FUN=function(p)p.adjust(p,"BH",n=6L))
save_tab(anc,"ANCOVA")
save_tab(anc_means,"ANCOVA_means")
# Inferences are conditional on the measurement solutions. Student-level
# multipliers share the same draw across equations, retaining their covariance.
set.seed(2751001L)
multipliers <- matrix(rnorm(D*G),nrow=D,ncol=G)
wild_draw <- function(f) rbind(f$b,sweep(multipliers%*%f$influence,2,f$b,"+"))
one_test <- function(fit,terms) {
  L <- diag(length(fit$b))[match(terms,names(fit$b)),,drop=FALSE]
  wald_stat(fit$b,fit$V,L)
}
fdr <- function(p,family) ave(p,family,FUN=function(x)p.adjust(x,"BH"))
# Bias corrected bootstrap for regular models. Also retain case bootstrap
# for the measurement-error models as a conditional diagnostic only.
summarise_draw <- function(x,method) {
  obs <- unname(x[1])
  v <- unname(x[-1])
  if(method=="BC") return(bc(v,obs,TRUE))
  ci <- quantile(v,c(.025,.975),type=6,names=FALSE)
  p <- min(1,2*(min(sum(v<=0),sum(v>=0))+.5)/(length(v)+1))
  c(estimate=obs,lo=ci[1],hi=ci[2],p=p)
}
effects <- function(aa,bb,mdl,mod,method,fa,fb) {
  id <- mdl$tags
  a <- aa[,id,drop=FALSE]
  b <- bb[,"m"]
  cp <- bb[,id,drop=FALSE]
  store <- list()
  append_block <- function(mat,kind,group=kind,fit=NULL,terms=NULL,labels=colnames(mat)) {
    res <- t(apply(mat,2,summarise_draw,method=method))
    if(!is.null(fit)) {
      res[,"p"] <- vapply(terms,function(t) unname(one_test(fit,t)["p"]),numeric(1))
      if(method=="multiplier"){
        half <- qnorm(.975)*sqrt(diag(fit$V)[terms])
        res[,"lo"] <- res[,"estimate"]-half
        res[,"hi"] <- res[,"estimate"]+half
      }
    }
    store[[length(store)+1]] <<- data.frame(kind,group,tag=labels,res,test=if(is.null(fit))method else "HC1",row.names=NULL)
  }
  append_block(a,"a",fit=fa,terms=id)
  append_block(cp,"direct",fit=fb,terms=id)
  append_block(bb[,"m",drop=FALSE],"b","main",fb,"m","M")
  if(!mod){
    append_block(a*b,"indirect")
    append_block(a*b+cp,"total")
  } else {
    ztags <- paste0("z",id)
    az <- aa[,ztags,drop=FALSE]
    cz <- bb[,ztags,drop=FALSE]
    bz <- bb[,"mz"]
    append_block(az,"aZ",fit=fa,terms=ztags,labels=id)
    append_block(cz,"directZ",fit=fb,terms=ztags,labels=id)
    append_block(bb[,"mz",drop=FALSE],"bZ","interaction",fb,"mz","M")
    contrast <- function(t)(a+az*t)*(b+bz*t)
    vals <- list(low=contrast(-sigma),mean=contrast(0),high=contrast(sigma))
    for (lev in names(vals)) {
      vv <- vals[[lev]]
      append_block(vv,lev,"conditional")
      sums <- sapply(1:3,function(j)rowSums(vv[,mdl$groups==j,drop=FALSE]))
      append_block(sums,paste0("sum_",lev),"sums",labels=codes)
    }
    append_block(vals$high-vals$low,"high_minus_low")
  }
  out <- do.call(rbind,store)
  out$bh <- fdr(out$p,out$group)
  out
}
all_results <- list()
analyse <- function(spec,mdl,tot,mod,rho=1){
  stage <- if(mod) "moderated" else "simple"
  ea <- design_eq(mdl,"m",mod)
  eb <- design_eq(mdl,"y",mod)
  err <- (1-rho)*var(w)
  fa <- score_fit(mdl$xx,ea,err)
  fb <- score_fit(mdl$xx,eb,err)
  aa <- boot_eq(tot,ea,rho)
  bb <- boot_eq(tot,eb,rho)
  good <- complete.cases(aa,bb)
  stopifnot(good[1],max(abs(fa$b-aa[1,]))<1e-8,max(abs(fb$b-bb[1,]))<1e-8)
  if(rho==1 && spec!="BCH") {
    for(e in list(ea,eb)){
      check <- cluster_fit(mdl$X[,e$nm],get(e$eq))
      here_fit <- if(e$eq=="m")fa else fb
      stopifnot(max(abs(check$b-here_fit$b))<1e-8,max(abs(check$V-here_fit$V))<1e-7)
    }
  }
  n_valid <- sum(good)-1L
  cat(spec,stage,"valid",n_valid,"\n")
  tests <- list()
  for(zpath in if(mod)c(FALSE,TRUE) else FALSE) {
    fam <- if(zpath) "interaction" else "main"
    for(j in 1:3) {
      tags <- mdl$tags[mdl$groups==j]
      if(zpath)tags <- paste0("z",tags)
      for(kind in c("a","direct")){
        stat <- one_test(if(kind=="a")fa else fb,tags)
        tests[[length(tests)+1]] <- data.frame(family=fam,path=kind,domain=codes[j],t(stat))
      }
    }
    stat <- one_test(fb,if(zpath)"mz" else "m")
    tests[[length(tests)+1]] <- data.frame(family=fam,path="b",domain="M",t(stat))
  }
  omnibus <- do.call(rbind,tests)
  omnibus$bh <- fdr(omnibus$p,omnibus$family)
  res <- list()
  for(method in c("BC","multiplier")){
    if(method=="BC"){
      ag <- aa[good,,drop=FALSE]
      bg <- bb[good,,drop=FALSE]
    } else {
      ag <- wild_draw(fa)
      bg <- wild_draw(fb)
    }
    est <- effects(ag,bg,mdl,mod,method,fa,fb)
    for(kind in c("b","bZ")){
      ix <- which(est$kind==kind)
      if(length(ix)) est$bh[ix] <- omnibus$bh[omnibus$path=="b" & omnibus$family==est$group[ix]]
    }
    res[[method]] <- data.frame(method,est)
  }
  all_eff <- do.call(rbind,res)
  meta <- data.frame(spec,stage,rho)
  cov <- function(f) list(estimate=f$b,se=sqrt(diag(f$V)))
  diagnostic <- data.frame(meta,attempts=D,valid=n_valid,min_eig_a=fa$eigen,min_eig_y=fb$eigen,
       b=unname(fb$b["m"]),bz=if(mod) unname(fb$b["mz"]) else NA,
       se_bz=if(mod)sqrt(fb$V["mz","mz"]) else NA)
  list(omnibus=data.frame(meta,omnibus),effects=data.frame(meta,all_eff),diagnostic=diagnostic)
}
# All models compare with the same LPA, adjusting one feature at a time.
# Each categorical reference is the lowest mean-item class, also the class
# with the lowest observed self-harm mean within that categorical solution.
for (nm in c("LPA","BCH","LCA","LCA4")) {
  refs <- if(nm %in% c("LPA","BCH")) c(3,1,1) else c(1,1,1)
  model <- make_model(get(nm),refs)
  tot <- summed(model$xx)
  for(mod in c(FALSE,TRUE)) {
    results <- analyse(nm,model,tot,mod)
    all_results[[length(all_results)+1L]] <- results
  }
  if(nm=="LPA") for(r in c(.85,.73,.65)) {
    all_results[[length(all_results)+1L]] <- analyse(paste0("ME",round(100*r)),model,tot,TRUE,r)
  }
}
for(what in names(all_results[[1]])) {
  v <- do.call(rbind,lapply(all_results,"[[",what))
  save_tab(v,what)
}
cat("Completed.\n")
