here <- dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])))
source(file.path(here,"inputs.R"),encoding="UTF-8")
discrete_fit <- function(k) {
  prob <- matrix(runif(15*k,.01,1),15,k)
  for(j in c(1L,6L,11L)) {
    ix <- j:(j+4L)
    prob[ix,] <- sweep(prob[ix,,drop=FALSE],2,colSums(prob[ix,,drop=FALSE]),"/")
  }
  prior <- rep(1/k,k)
  last <- -Inf
  for(iter in seq_len(5000L)) {
    mix <- sweep(prob[cell_id[,1],,drop=FALSE]*prob[cell_id[,2],,drop=FALSE]*
      prob[cell_id[,3],,drop=FALSE],2,prior,"*")
    total <- rowSums(mix)
    if(any(total<=0)) return(NULL)
    ll <- sum(freq*log(total))
    z <- mix/total
    if(ll-last< -1e-7) stop("Categorical EM likelihood decreased.")
    if(ll-last<1e-8) break
    last <- ll
    mass <- colSums(z*freq)
    if(any(mass<1e-8)) return(NULL)
    prob <- sweep(crossprod(h,z*freq),2,mass,"/")
    prior <- mass/n
  }
  if(iter==5000L) return(NULL)
  means <- matrix(NA_real_,3,k)
  for(j in 1:3) {
    ix <- (5*j-4):(5*j)
    stopifnot(max(abs(colSums(prob[ix,,drop=FALSE])-1))<1e-7)
    means[j,] <- drop(crossprod(1:5,prob[ix,,drop=FALSE]))
  }
  list(k=k,ll=ll,means=means,z=z[rid,,drop=FALSE],prob=prob,prior=prior)
}
n <- nrow(d)
stopifnot(n==508L)
ari <- function(g,y) {
 t <- table(g,y)
 p <- sum(choose(t,2));a <- sum(choose(rowSums(t),2));b <- sum(choose(colSums(t),2))
 e <- a*b/choose(sum(t),2);(p-e)/((a+b)/2-e)
}
dest <- commandArgs(TRUE)[2]
dir.create(dest, showWarnings=FALSE, recursive=TRUE)
allfits <- list()
set.seed(882091)
for (domain in names(indicators)) {
 x <- unname(sapply(d[indicators[[domain]]],function(v) as.numeric(as.character(v))))
 stopifnot(all(x %in% 1:5))
 key <- 1L+(x[,1]-1L)+5L*(x[,2]-1L)+25L*(x[,3]-1L)
 all_freq <- tabulate(key,125);keep <- which(all_freq>0)
 pat <- as.matrix(expand.grid(1:5,1:5,1:5))[keep,,drop=FALSE]
 freq <- all_freq[keep];rid <- match(key,keep)
 h <- do.call(cbind,lapply(1:3,function(j) 1*outer(pat[,j],1:5,"==")))
 cell_id <- sweep(pat,2,c(0,5,10),"+")
 df_one <- sum(apply(x,2,function(v) length(unique(v))-1))
 orig <- factor(d[[paste0(domain,"_class")]],levels=1:4)
 cat("\n",domain,"patterns",length(keep),"free item parameters per class",df_one,"\n")
 models <- list()
 for(k in 1:5) {
   nk <- if(k==1) 1L else 100L
   fits <- lapply(seq_len(nk),function(i)discrete_fit(k))
   lls <- vapply(fits,function(a)if(is.null(a)) -Inf else a$ll,0.0)
   w <- which.max(lls);stopifnot(is.finite(lls[w]))
   obj <- fits[[w]]
   stopifnot(max(abs(rowSums(obj$z)-1))<1e-6,abs(sum(obj$prior)-1)<1e-7)
   if(k==1) stopifnot(abs(sum(apply(x,2,function(u){v<-table(u);sum(v*log(v/n))}))-obj$ll)<0.0001)
   g <- max.col(obj$z,ties.method="first")
   tie <- sum(apply(obj$z,1,function(v)sum(v>=max(v)-1e-6)>1))
   p <- (df_one+1)*k-1
   bic <- -2*obj$ll+p*log(n)
   aic <- -2*obj$ll+p*2
   ent <- if(k==1) NA_real_ else 1+sum(obj$z*log(pmax(obj$z,1e-300)))/(n*log(k))
   stats <- data.frame(domain,k,npar=p,patterns=length(keep),attempts=nk,valid=sum(is.finite(lls)),
                       hits=sum(lls>=lls[w]-.001),ll=obj$ll,aic,bic,entropy=ent,ARI=ari(orig,g),
                       min_n=min(tabulate(g,k)),ties=tie)
   allfits[[length(allfits)+1]] <- stats
   models[[k]] <- list(bic=bic,cls=g,fit=obj)
   cat(sprintf("k=%i valid=%i hits=%.0f ll=%.5f aic=%.2f bic=%.2f ARI=%.3f tied=%i freq=%s\n", k,sum(is.finite(lls)),sum(lls>=lls[w]-0.001),obj$ll,aic,bic,ari(orig,g),tie,paste(tabulate(g,nbins=k),collapse="/")))
 }
 w <- which.min(sapply(models,function(x)x$bic))
 for (k in unique(c(w,4L))) {
  cat("model",k,"indicator means and cross classifications\n")
  print(round(models[[k]]$fit$means,2))
  print(table(orig,models[[k]]$cls))
  fit <- models[[k]]$fit
  fit$z <- NULL
  saveRDS(fit,file.path(dest,paste0(domain,k,"_aggregate.rds")))
 }
}

write.csv(do.call(rbind,allfits),file.path(dest,"LCA_fit.csv"),row.names=FALSE)
