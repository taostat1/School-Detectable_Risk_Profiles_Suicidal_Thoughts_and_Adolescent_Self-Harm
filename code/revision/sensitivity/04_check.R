here <- dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])))
source(file.path(here,"02_moments.R"),encoding="UTF-8")
# Independently verify the BCH normal equations and sandwich using the explicit
# 64-row expansion for each record. These expanded data are never written out.
obj <- make_model(BCH,c(3,1,1))
cells <- as.matrix(expand.grid(1:4,1:4,1:4))
ix <- rep(seq_len(N),each=nrow(cells))
lab <- cells[rep(seq_len(nrow(cells)),N),]
joint_w <- Reduce("*",lapply(1:3,function(j)BCH[[j]][cbind(ix,lab[,j])]))
stopifnot(max(abs(rowsum(joint_w,ix)-1))<1e-7)
full_x <- obj$X[ix,]
for(j in 1:3) for(k in 1:4){
  tag <- paste0(codes[j],k)
  if(!tag %in% colnames(full_x)) next
  full_x[,tag] <- as.numeric(lab[,j]==k)
  full_x[,paste0("z",tag)] <- full_x[,tag]*w[ix]
}
for(mod in c(FALSE,TRUE)) for(eq in c("m","y")) {
  e <- design_eq(obj,eq,mod)
  f <- score_fit(obj$xx,e)
  xx <- full_x[,e$nm]
  yy <- get(eq)[ix]
  bread <- solve(crossprod(xx,joint_w*xx))
  coef_direct <- drop(bread%*%crossprod(xx,joint_w*yy))
  psi <- rowsum(xx*(joint_w*(yy-drop(xx%*%coef_direct))),cluster[ix],reorder=FALSE)
  V <- bread%*%crossprod(psi)%*%bread*G/(G-1)*(N-1)/(N-e$n)
  stopifnot(max(abs(coef_direct-f$b))<1e-7,max(abs(V-f$V))<1e-7)
}
cat("Joint 64-cell BCH estimates and HC1 checked.\n")
# Direct EIV computation, including a numerical check on the influence function.
ord <- make_model(LPA,c(3,1,1))
for(eq in c("m","y")){
  e <- design_eq(ord,eq,TRUE)
  X <- ord$X[,e$nm]
  L <- ord$X[,c(ord$load,if(eq=="y")"m")]
  response <- get(eq)
  evaluate <- function(weight,rho) {
    mw <- weighted.mean(w,weight)
    v <- weighted.mean((w-mw)^2,weight)*N/(N-1)
    S <- crossprod(X,X*weight)
    P <- e$wz
    S[P,P] <- S[P,P]-(1-rho)*v*crossprod(L,L*weight)
    solve(S,crossprod(X,response*weight))
  }
  for(rho in c(.65,.73,.85)){
    f <- score_fit(ord$xx,e,var(w)*(1-rho))
    stopifnot(max(abs(evaluate(rep(1,N),rho)-f$b))<1e-8)
    for(g in seq(1L,G,by=23L)){
      a <- as.numeric(cluster==g)*1e-4
      fd <- (evaluate(1+a,rho)-evaluate(1-a,rho))/(2e-4)
      ref <- f$influence[g,]/sqrt((G/(G-1))*((N-1)/(N-e$n)))
      stopifnot(max(abs(fd-ref))<1e-7)
    }
  }
}
cat("Family correction, including score Jacobians, checked.\n")
# Delta method for the joint null of all ab's within a domain.
alljoint <- list()
for(nm in c("LPA","BCH","LCA","LCA4","ME85","ME73","ME65")){
  rel <- startsWith(nm,"ME")
  model <- make_model(if(rel)LPA else get(nm),if(startsWith(nm,"LCA"))c(1,1,1) else c(3,1,1))
  rho <- if(rel)as.numeric(substring(nm,3))/100 else 1
  for(mod in if(rel) TRUE else c(FALSE,TRUE)){
    fa <- score_fit(model$xx,design_eq(model,"m",mod),var(w)*(1-rho))
    fb <- score_fit(model$xx,design_eq(model,"y",mod),var(w)*(1-rho))
    for(j in 1:3){
      tags <- model$tags[model$groups==j]
      ab <- fa$b[tags]*fb$b["m"]
      inf <- fa$influence[,tags,drop=FALSE]*fb$b["m"]+outer(fb$influence[,"m"],fa$b[tags])
      chi <- drop(crossprod(ab,solve(crossprod(inf),ab)))
      alljoint[[length(alljoint)+1L]] <- data.frame(spec=nm,stage=if(mod)"moderated" else "simple",
        domain=codes[j],chi=chi,df=length(ab),p=pchisq(chi,length(ab),lower.tail=FALSE))
    }
  }
}
overall <- do.call(rbind,alljoint)
overall$bh <- ave(overall$p,overall$spec,overall$stage,FUN=function(p)p.adjust(p,"BH"))
print(head(overall))
save_tab(overall,"joint_indirect")
# Precision check around the 5% threshold, independent nonparametric cluster draws.
set.seed(570621)
ea <- design_eq(obj,"m",FALSE)
eb <- design_eq(obj,"y",FALSE)
draw_list <- list()
for(batch in 1:5){
  counts <- replicate(D,tabulate(sample.int(G,G,replace=TRUE),G))
  tot <- summed(obj$xx)
  a <- boot_eq(tot,ea,1)
  b <- boot_eq(tot,eb,1)
  keep <- complete.cases(a,b)
  if(batch>1)keep[1] <- FALSE
  draw_list[[batch]] <- a[keep,obj$tags]*b[keep,"m"]
}
ab <- do.call(rbind,draw_list)
out <- data.frame(tag=obj$tags,t(apply(ab,2,function(v)bc(unname(v[-1]),unname(v[1]),TRUE))),kept=nrow(ab)-1L)
out$bh <- p.adjust(out$p,"BH")
save_tab(out,"BCH_precision")
print(out)
