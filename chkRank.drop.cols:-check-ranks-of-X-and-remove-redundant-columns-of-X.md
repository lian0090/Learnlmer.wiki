The core function is this, return the columns of X that corresponds to the first k pivot of X. 
```R
  keep <- qr.X$pivot[seq_len(rnkX)]
  X=X[,keep]
```

```R
chkRank.drop.cols <- function(X, kind, tol = 1e-7, method = "qr.R") {
    ## Test and match arguments:
    stopifnot(is.matrix(X))
    kinds <- eval(formals(lmerControl)[["check.rankX"]])
    ## c("message+drop.cols", "ignore",
    ##   "silent.drop.cols", "warn+drop.cols", "stop.deficient"),

    if(kind == "ignore") return(X)
    ## else :
    p <- ncol(X)
    if (kind == "stop.deficient") {
        if ((rX <- rankMatrix(X, tol=tol, method=method)) < p)
            stop(gettextf("the fixed-effects model matrix is column rank deficient (rank(X) = %d < %d = p); the fixed effects will be jointly unidentifiable",
                          rX, p),
                 call. = FALSE)
    } else {
        ## kind is one of "message+drop.cols", "silent.drop.cols", "warn+drop.cols"
        ## --> consider to drop extraneous columns: "drop.cols":

        ## Perform the qr-decomposition of X using LINPACK method,
        ## as we need the "good" pivots (and the same as lm()):
        ## FIXME: strongly prefer rankMatrix(X, method= "qr.R")
        qr.X <- qr(X, tol = tol, LAPACK = FALSE)
        rnkX <- qr.X$rank
        if (rnkX == p)
            return(X) ## return X if X has full column rank
        if (kind != "silent.drop.cols") { ## message about no. dropped columns:
	    msg <- sprintf(ngettext(p - rnkX,
			"fixed-effect model matrix is rank deficient so dropping %d column / coefficient",
			"fixed-effect model matrix is rank deficient so dropping %d columns / coefficients"),
			   p - rnkX)
            (if(kind == "warn+drop.cols") warning else message)(msg, domain = NA)
        }
        ## Save properties of X
        contr <- attr(X, "contrasts")
        asgn <- attr(X, "assign")

        ## Return the columns correponding to the first qr.x$rank pivot
        ## elements of X:
        keep <- qr.X$pivot[seq_len(rnkX)]
        X <- X[, keep, drop = FALSE]
	if (rankMatrix(X, tol=tol, method=method) < ncol(X))
            stop(gettextf("Dropping columns failed to produce full column rank design matrix"),
                 call. = FALSE)

        ## Re-assign relevant attributes:
        if(!is.null(contr)) attr(X, "contrasts") <- contr
        if(!is.null(asgn))  attr(X, "assign")    <- asgn[keep]
    }
    X
}

## NA predict and restore rownames of original data if necessary
napredictx <- function(x,...) {
    res <- napredict(x)
}
```