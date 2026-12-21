source(file.path(here,"inputs.R"),encoding="UTF-8")
suppressPackageStartupMessages(library(mclust))
m <- outcomes$thoughts
y <- outcomes$self_harm
family_items <- sapply(data[qn[c(4,36)]], numeric_value)
family_score <- rowMeans(family_items)
w <- family_score-mean(family_score)
sigma <- sd(w)
alpha <- 2*(1-sum(diag(cov(family_items)))/var(rowSums(family_items)))
stopifnot(all(is.finite(w)),N==508,abs(alpha-.73)<.005)
domains <- names(indicators)
codes <- c("A","I","B")
save_tab <- function(tab, name) write.csv(tab,file.path(dest,paste0(name,".csv")),row.names=FALSE,na="")
save_tab(data.frame(N,mean_age=mean(age),mean_family=mean(family_score),sd_family=sigma,alpha=alpha,sd_y=sd(y)),"design")
class_metrics <- crossings <- error_matrices <- list()
LPA <- BCH <- LCA <- LCA4 <- list()
fit_list <- read.csv(file.path(dest,"LCA_fit.csv"))
for (j in seq_along(domains)) {
  domain <- domains[j]
  x <- unname(sapply(data[indicators[[domain]]],numeric_value))
  fit <- Mclust(x,G=4,modelNames="EEI",verbose=FALSE)
  original <- numeric_value(data[[paste0(domain,"_class")]])
  aligned <- apply(table(original,fit$classification),1,which.max)
  z <- fit$z[,aligned]
  stopifnot(all(max.col(z,ties.method="first")==original))
  hard <- diag(4)[original,]
  Q <- crossprod(hard,z) %*% diag(1/colSums(z))
  # Rows of Q are modal assignments, columns are latent classes.
  # The row of the inverse classification matrix is selected by the modal class.
  BCH[[j]] <- hard %*% solve(t(Q))
  stopifnot(max(abs(colSums(BCH[[j]])-colSums(z)))<1e-6,max(abs(rowSums(BCH[[j]])-1))<1e-8)
  LPA[[j]] <- hard
  error_matrices[[j]] <- data.frame(domain,assigned=1:4,round(Q,10),cond=kappa(Q,exact=TRUE))
  fit_domain <- subset(fit_list, fit_list$domain==domains[j])
  k_bic <- fit_domain$k[which.min(fit_domain$bic)]
  for (spec in c("LPA","LCA","LCA4")) {
    if(spec=="LPA") {
      post <- z
      pred <- original
      mu <- t(fit$parameters$mean[,aligned])
    } else {
      k <- if(spec=="LCA") k_bic else 4L
      model <- readRDS(file.path(dest,paste0(domain,k,"_aggregate.rds")))
      ord <- order(colSums(model$means))
      likelihood <- model$prob[x[,1],,drop=FALSE]*model$prob[x[,2]+5,,drop=FALSE]*model$prob[x[,3]+10,,drop=FALSE]
      mass <- sweep(likelihood,2,model$prior,"*")
      stopifnot(abs(sum(log(rowSums(mass)))-model$ll)<1e-5)
      post <- (mass/rowSums(mass))[,ord,drop=FALSE]
      mu <- t(model$means[,ord,drop=FALSE])
      pred <- max.col(post,ties.method="first")
      if (spec=="LCA") LCA[[j]] <- diag(k)[pred,] else LCA4[[j]] <- diag(k)[pred,]
      cross <- table(factor(original,levels=1:4),factor(pred,levels=seq_len(k)))
      crossings[[length(crossings)+1L]] <- data.frame(spec,domain,old=rep(1:4,k),new=rep(seq_len(k),each=4),n=as.vector(cross))
    }
    K <- ncol(post)
    class_metrics[[length(class_metrics)+1L]] <- data.frame(spec,domain,class=seq_len(K),n=tabulate(pred,K),
      AvePP=as.numeric(tapply(apply(post,1,max),pred,mean)),model_n=colSums(post),item1=mu[,1],item2=mu[,2],item3=mu[,3],
      M_mean=as.numeric(tapply(m,pred,mean)),Y_mean=as.numeric(tapply(y,pred,mean)))
  }
}
save_tab(do.call(rbind,class_metrics),"profile_means")
save_tab(do.call(rbind,crossings),"crosswalk")
save_tab(do.call(rbind,error_matrices),"classification")
stopifnot(identical(vapply(LCA,ncol,0L),c(4L,2L,2L)))
D <- 10000L
set.seed(2026L)
# Same cluster bootstrap draws as in the manuscript. Count duplicate clusters as separate draws.
counts <- replicate(D,tabulate(sample.int(G,G,replace=TRUE),G))
stopifnot(all(colSums(counts)==G))
cluster_sum <- function(mat) rowsum(mat,cluster,reorder=FALSE)
summed <- function(mat) {
  by_id <- cluster_sum(mat)
  rbind(colSums(mat),crossprod(counts,by_id))
}
w_summary <- summed(cbind(1,w,w^2))
draw_var <- (w_summary[,3]-w_summary[,2]^2/w_summary[,1])/(w_summary[,1]-1)
stopifnot(abs(draw_var[1]-var(w))<1e-10)
# One row per questionnaire, one column per distinct cross-product. Within a
# domain, class indicators are mutually exclusive and idempotent. Between
# domains, multiply the separate BCH weights. This gives the same moments as
# expanding all 4 x 4 x 4 class combinations and using joint BCH weights.
products <- function(X,grp,cls,multipliers,prob){
  pair <- which(upper.tri(matrix(0,ncol(X),ncol(X)),diag=TRUE),arr.ind=TRUE)
  first <- pair[,1]
  second <- pair[,2]
  xx <- X[,first,drop=FALSE]*X[,second,drop=FALSE]
  same <- which(grp[first]>0 & grp[first]==grp[second])
  for (ind in same) {
    u <- first[ind]
    v <- second[ind]
    if (cls[u]!=cls[v]) xx[,ind] <- 0 else {
      xx[,ind] <- prob[[grp[u]]][,cls[u]]*multipliers[,u]*multipliers[,v]
    }
  }
  where <- matrix(0L,ncol(X),ncol(X),dimnames=list(colnames(X),colnames(X)))
  where[pair] <- seq_len(nrow(pair))
  where[lower.tri(where)] <- t(where)[lower.tri(where)]
  list(xx=xx,map=where)
}
# Set up a cross-product engine, shared by the two OLS equations.
make_model <- function(p,refs) {
  groups <- rep(seq_along(p),vapply(p,ncol,integer(1))-1L)
  class_id <- unlist(Map(function(x,r)setdiff(seq_len(ncol(x)),r),p,refs))
  tags <- paste0(codes[groups],class_id)
  dummy <- do.call(cbind,Map(function(x,r)x[,-r,drop=FALSE],p,refs))
  colnames(dummy) <- tags
  X <- cbind(const=1,dummy,age=age_c,sex=sex,m=m,z=w,dummy*w,mz=m*w,y=y)
  htags <- paste0("z",tags)
  colnames(X)[(ncol(X)-1-length(tags)):(ncol(X)-2)] <- htags
  group <- c(0,groups,0,0,0,0,groups,0,0)
  cls <- c(0,class_id,0,0,0,0,class_id,0,0)
  mult <- matrix(1,N,ncol(X))
  mult[,match(htags,colnames(X))] <- w
  mm <- products(X,group,cls,mult,p)
  list(tags=tags,groups=groups,xx=mm$xx,map=mm$map,X=X,
       base=c("const",tags,"age","sex"),z=c("z",htags),load=c("const",tags))
}
# The classical additive-error correction replaces the product block
# (Z L)'(Z L) by (Z L)'(Z L) - (1-rho)*var(Z)*L'L. L includes M in the Y
# equation, so the family main effect and all products are corrected jointly.
# A Gaussian multiplier sensitivity below avoids discarding indefinite
# replicate moments when the reliability is low or a cell is very small.
design_eq <- function(obj,eq,moderated) {
  isY <- eq=="y"
  nm <- c(obj$base,if(isY)"m",if(moderated)obj$z,if(moderated && isY)"mz")
  wcols <- if(moderated) c(obj$z,if(isY)"mz")
  loads <- if(moderated) c(obj$load,if(isY)"m")
  list(nm=nm,eq=eq,n=length(nm),xx=obj$map[nm,nm],xy=obj$map[nm,eq],
       wz=match(wcols,nm),ll=if(moderated)obj$map[loads,loads])
}
# Assemble the estimating-equation sandwich, treating the fitted BCH matrix
# as fixed. Include the influence of estimating the observed family variance.
score_fit <- function(xx,e,v_error=0) {
  p <- e$n
  Gram <- matrix(colSums(xx[,e$xx,drop=FALSE]),p,p)
  xy <- colSums(xx[,e$xy,drop=FALSE])
  off <- e$wz
  if (v_error>0) {
    LL <- matrix(colSums(xx[,e$ll,drop=FALSE]),length(off),length(off))
    Gram[off,off] <- Gram[off,off]-v_error*LL
  }
  bread <- chol2inv(chol(Gram))
  b <- drop(bread%*%xy)
  names(b) <- e$nm
  scores <- xx[,e$xy,drop=FALSE]
  for(j in seq_len(p)) scores[,j] <- scores[,j]-drop(xx[,e$xx[j,],drop=FALSE]%*%b)
  if(v_error>0){
    dv <- (w^2-mean(w^2))*v_error/sum(w^2)
    for (j in seq_along(off)) {
      scores[,off[j]] <- scores[,off[j]] + v_error*drop(xx[,e$ll[j,],drop=FALSE]%*%b[off]) +
                         dv*sum(LL[j,]*b[off])
    }
  }
  stopifnot(max(abs(colSums(scores)))<1e-6)
  infl <- (cluster_sum(scores)%*%bread)*sqrt((G/(G-1))*((N-1)/(N-p)))
  colnames(infl) <- e$nm
  list(b=b,V=crossprod(infl),influence=infl,eigen=min(eigen(Gram,symmetric=TRUE,only.values=TRUE)$values))
}
# Nonparametric case resampling. No ridge or inverse is substituted for a singular fit.
boot_eq <- function(tot,e,rho) {
  p <- e$n
  xy <- tot[,e$xy,drop=FALSE]
  g <- tot[,e$xx,drop=FALSE]
  if(rho<1){
    pos <- as.vector(outer(e$wz,p*(e$wz-1),"+"))
    g[,pos] <- g[,pos,drop=FALSE]-(1-rho)*draw_var*tot[,e$ll,drop=FALSE]
  }
  out <- matrix(NA_real_,nrow(tot),p,dimnames=list(NULL,e$nm))
  for(i in seq_len(nrow(tot))) {
    R <- tryCatch(chol(matrix(g[i,],p,p)),error=function(e) NULL)
    if(is.null(R) || min(diag(R))<1e-6) next
    out[i,] <- backsolve(R,forwardsolve(t(R),xy[i,]))
  }
  out
}
