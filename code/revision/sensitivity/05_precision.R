here <- dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])))
source(file.path(here,"02_moments.R"),encoding="UTF-8")
# Precision audit, using identical resampling blocks for both fits.
# The 20 groups of 10,000 draws also give a delete-one-group Monte Carlo SE.
set.seed(1293817L)
models <- lapply(list(LPA=LPA,BCH=BCH),function(p){
  mod <- make_model(p,c(3,1,1))
  ea <- design_eq(mod,"m",FALSE)
  eb <- design_eq(mod,"y",FALSE)
  keep <- sort(unique(c(ea$xx,ea$xy,eb$xx,eb$xy)))
  compress <- function(e){
    e$xy <- match(e$xy,keep)
    e$xx <- matrix(match(e$xx,keep),e$n)
    e
  }
  list(a=compress(ea),b=compress(eb),tags=mod$tags,xx=mod$xx[,keep])
})
res <- setNames(list(list(),list()),names(models))
for(batch in 1:20) {
  counts <- replicate(D,tabulate(sample.int(G,G,replace=TRUE),G))
  for(s in names(models)){
    obj <- models[[s]]
    agg <- summed(obj$xx)
    a <- boot_eq(agg,obj$a,1)
    b <- boot_eq(agg,obj$b,1)
    mask <- complete.cases(a,b)
    if(batch>1)mask[1] <- FALSE
    res[[s]][[batch]] <- a[mask,obj$tags,drop=FALSE]*b[mask,"m"]
  }
  cat("Precision batch",batch,"of 20\n")
}
tables <- list()
for(s in names(res)){
  batches <- res[[s]]
  ab <- do.call(rbind,batches)
  out <- data.frame(tag=colnames(ab),t(apply(ab,2,function(v)bc(unname(v[-1]),unname(v[1]),TRUE))),kept=nrow(ab)-1L)
  out$bh <- p.adjust(out$p,"BH")
  obs <- ab[1,]
  batches[[1]] <- batches[[1]][-1,]
  ranks <- t(vapply(batches,function(x)c(nrow(x),colSums(sweep(x,2,obs,"<")),colSums(x<=0)),numeric(19)))
  estimate <- function(cnt){
    n <- cnt[1]
    z <- qnorm(pmax(.5/n,pmin(1-.5/n,cnt[2:10]/n)))
    p <- 2*pnorm(-abs(qnorm((cnt[11:19]+.5)/(n+1))-2*z))
    p.adjust(p,"BH")
  }
  stopifnot(max(abs(estimate(colSums(ranks))-out$bh))<1e-10)
  jack <- apply(ranks,1,function(z)estimate(colSums(ranks)-z))
  out$mcse <- apply(jack,1,sd)*19/sqrt(20)
  print(data.frame(spec=s,out)[c(2,6,7,8),],digits=7)
  tables[[s]] <- data.frame(spec=s,out)
}
save_tab(do.call(rbind,tables),"precision200k")
