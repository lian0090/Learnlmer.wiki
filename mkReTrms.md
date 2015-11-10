```R
mkReTrms
<-function (bars, fr) 
{
    if (!length(bars)) 
        stop("No random effects terms specified in formula")
    stopifnot(is.list(bars), vapply(bars, is.language, NA), inherits(fr, 
        "data.frame"))
    names(bars) <- unlist(lapply(bars, function(x) deparse(x[[3]])))
    term.names <- unlist(lapply(bars, function(x) paste(deparse(x), 
        collapse = " ")))
    mkBlist <- function(x) {
##get local data.frame (frloc<-fr)        
frloc <- fr
       
        ##change all the variables under the bar to be factors. 
        for (i in all.vars(x[[3]])) {
            if (!is.null(frloc[[i]])) 
                frloc[[i]] <- factor(frloc[[i]])
        }
        if (is.null(ff <- tryCatch(eval(substitute(factor(fac), 
            list(fac = x[[3]])), frloc), error = function(e) NULL))) 
            stop("couldn't evaluate grouping factor ", deparse(x[[3]]), 
                " within model frame:", " try adding grouping factor to data ", 
                "frame explicitly if possible")
        if (all(is.na(ff))) 
            stop("Invalid grouping factor specification, ", deparse(x[[3]]))
        nl <- length(levels(ff))
### evaluate the term above the bar
        mm <- model.matrix(eval(substitute(~foo, list(foo = x[[2]]))), 
            frloc)
        nc <- ncol(mm)
        nseq <- seq_len(nc)
        sm <- as(ff, "sparseMatrix")
        if (nc > 1) 
            sm <- do.call(rBind, lapply(nseq, function(i) sm))
        sm@x[] <- t(mm[!is.na(ff), ])
        if (nc > 1) 
            sm <- sm[as.vector(matrix(seq_len(nc * nl), ncol = nl, 
                byrow = TRUE)), ]
        list(ff = ff, sm = sm, nl = nl, cnms = colnames(mm))
    }
    blist <- lapply(bars, mkBlist)
    nl <- vapply(blist, `[[`, 0L, "nl")
    if (any(diff(nl) > 0)) {
        ord <- rev(order(nl))
        blist <- blist[ord]
        nl <- nl[ord]
    }
    Ztlist <- lapply(blist, "[[", "sm")
    Zt <- do.call(rBind, Ztlist)
    names(Ztlist) <- term.names
    q <- nrow(Zt)
    cnms <- lapply(blist, "[[", "cnms")
    nc <- vapply(cnms, length, 0L)
    nth <- as.integer((nc * (nc + 1))/2)
    nb <- nc * nl
    stopifnot(sum(nb) == q)
    boff <- cumsum(c(0L, nb))
    thoff <- cumsum(c(0L, nth))
    Lambdat <- t(do.call(sparseMatrix, do.call(rBind, lapply(seq_along(blist), 
        function(i) {
            mm <- matrix(seq_len(nb[i]), ncol = nc[i], byrow = TRUE)
            dd <- diag(nc[i])
            ltri <- lower.tri(dd, diag = TRUE)
            ii <- row(dd)[ltri]
            jj <- col(dd)[ltri]
            dd[cbind(ii, jj)] <- seq_along(ii)
            data.frame(i = as.vector(mm[, ii]) + boff[i], j = as.vector(mm[, 
                jj]) + boff[i], x = as.double(rep.int(seq_along(ii), 
                rep.int(nl[i], length(ii))) + thoff[i]))
        }))))
    thet <- numeric(sum(nth))
    ll <- list(Zt = Matrix::drop0(Zt), theta = thet, Lind = as.integer(Lambdat@x), 
        Gp = unname(c(0L, cumsum(nb))))
    ll$lower <- -Inf * (thet + 1)
    ll$lower[unique(diag(Lambdat))] <- 0
    ll$theta[] <- is.finite(ll$lower)
    Lambdat@x[] <- ll$theta[ll$Lind]
    ll$Lambdat <- Lambdat
    fl <- lapply(blist, "[[", "ff")
    fnms <- names(fl)
    if (length(fnms) > length(ufn <- unique(fnms))) {
        fl <- fl[match(ufn, fnms)]
        asgn <- match(fnms, ufn)
    }
    else asgn <- seq_along(fl)
    names(fl) <- ufn
    fl <- do.call(data.frame, c(fl, check.names = FALSE))
    attr(fl, "assign") <- asgn
    ll$flist <- fl
    ll$cnms <- cnms
    ll$Ztlist <- Ztlist
    ll
}
```

```R
> bars=findbars(RHSForm(formula))
> bars
[[1]]
Days | Subject
>  vapply(bars, is.language, NA)
Subject 
   TRUE 
 
> unlist(lapply(bars, function(x) deparse(x[[3]])))
  Subject 
"Subject" 
> term.names <- unlist(lapply(bars, function(x) paste(deparse(x), 
+         collapse = " ")))
         Subject 
"Days | Subject" 
> term.names
         Subject 
"Days | Subject" 
x=bars[[1]]
all.vars(x[[3]])
[1] "Subject"

> substitute(factor(fac),list(fac = x[[3]]))
factor(Subject)
> ff <- tryCatch(eval(substitute(factor(fac), 
+             list(fac = x[[3]])), frloc), error = function(e) NULL)
> ff
  [1] 308 308 308 308 308 308 308 308 308 308 309 309 309 309 309 309 309 309
 [19] 309 309 310 310 310 310 310 310 310 310 310 310 330 330 330 330 330 330
 [37] 330 330 330 330 331 331 331 331 331 331 331 331 331 331 332 332 332 332
 [55] 332 332 332 332 332 332 333 333 333 333 333 333 333 333 333 333 334 334
 [73] 334 334 334 334 334 334 334 334 335 335 335 335 335 335 335 335 335 335
 [91] 337 337 337 337 337 337 337 337 337 337 349 349 349 349 349 349 349 349
[109] 349 349 350 350 350 350 350 350 350 350 350 350 351 351 351 351 351 351
[127] 351 351 351 351 352 352 352 352 352 352 352 352 352 352 369 369 369 369
[145] 369 369 369 369 369 369 370 370 370 370 370 370 370 370 370 370 371 371
[163] 371 371 371 371 371 371 371 371 372 372 372 372 372 372 372 372 372 372
18 Levels: 308 309 310 330 331 332 333 334 335 337 349 350 351 352 369 ... 372
```

`all.vars`  Return a character vector containing all the names which occur in
     an expression or call.
```
> all.vars(formula)
[1] "Reaction" "Days"     "Subject" 
```