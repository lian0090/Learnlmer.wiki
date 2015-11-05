This is the core engine that transforms formula into matrixes and components recognizable by linear algebra functions. 

 <a href="https://dl.dropboxusercontent.com/u/13898422/Library/R/lme4/R/modular.R">lFormula in Library/R/lme4/R/modular.R in lme4</a>
```R
lFormula <- function(formula, data=NULL, REML = TRUE,
                     subset, weights, na.action, offset, contrasts = NULL,
                     control=lmerControl(), ...)
{
    control <- control$checkControl ## this is all we really need
mf <- mc <- match.call()
return()
    ignoreArgs <- c("start","verbose","devFunOnly","control")
    l... <- list(...)
    l... <- l...[!names(l...) %in% ignoreArgs]
    do.call("checkArgs",c(list("lmer"),l...))
    if (!is.null(list(...)[["family"]])) {
        ## lmer(...,family=...); warning issued within checkArgs
        mc[[1]] <- quote(lme4::glFormula)
        if (missing(control)) mc[["control"]] <- glmerControl()
        return(eval(mc, parent.frame()))
    }

    cstr <- "check.formula.LHS"
    checkCtrlLevels(cstr,control[[cstr]])
    ##create a data environment that contails all the variables in the formula. similar as using: devn=list2env(data)
    denv <- checkFormulaData(formula,data,checkLHS=(control$check.formula.LHS=="stop"))
    #mc$formula <- formula <- as.formula(formula,env=denv) ## substitute evaluated call
    formula <- as.formula(formula,env=denv)
    ## as.formula ONLY sets environment if not already explicitly set ...
    ## ?? environment(formula) <- denv
    # get rid of || terms so update() works as expected
   
    RHSForm(formula) <- expandDoubleVerts(RHSForm(formula))
    mc$formula <- formula

##match names, if not math, return 0 for that search. 
    m <- match(c("data", "subset", "weights", "na.action", "offset"),
               names(mf), 0)
    mf <- mf[c(1, m)]
    mf$drop.unused.levels <- TRUE
    mf[[1]] <- as.name("model.frame")
    fr.form <- subbars(formula) # substitute "|" by "+"
##All the variables in ‘formula’, ‘subset’ and in ‘...’ are looked for first in ‘data’ and then in the environment of ‘formula’, therefore, if there is no data argument, the environment in the formula is searched for. 
    environment(fr.form) <- environment(formula)
    ## (DRY! copied from glFormula)
    ## model.frame.default looks for these objects in the environment
    ## of the *formula* (see 'extras', which is anything passed in ...),
    ## so they have to be put there ...
    for (i in c("weights", "offset")) {
        if (!eval(bquote(missing(x=.(i)))))
            assign(i,get(i,parent.frame()),environment(fr.form))
    }
    mf$formula <- fr.form
#evaluate mf in the parent.frame of eval function, which is the current calling environment. It is the default argument
    fr <- eval(mf, parent.frame())
    ## store full, original formula & offset
    attr(fr,"formula") <- formula
    attr(fr,"offset") <- mf$offset
    n <- nrow(fr)
    ## random effects and terms modules
    reTrms <- mkReTrms(findbars(RHSForm(formula)), fr)
    checkNlevels(reTrms$flist, n=n, control)
    checkZdims(reTrms$Ztlist, n=n, control, allow.n=FALSE)
    checkZrank(reTrms$Zt, n=n, control, nonSmall = 1e6)

    ## fixed-effects model matrix X - remove random effect parts from formula:
    fixedform <- formula
    RHSForm(fixedform) <- if(is.null(nb <- nobars(RHSForm(fixedform)))) 1 else nb
    mf$formula <- fixedform
    ## re-evaluate model frame to extract predvars component
    fixedfr <- eval(mf, parent.frame())
    attr(attr(fr,"terms"),"predvars.fixed") <-
        attr(attr(fixedfr,"terms"),"predvars")
    X <- model.matrix(fixedform, fr, contrasts)#, sparse = FALSE, row.names = FALSE) ## sparseX not yet
    ## backward compatibility (keep no longer than ~2015):
    if(is.null(rankX.chk <- control[["check.rankX"]]))
        rankX.chk <- eval(formals(lmerControl)[["check.rankX"]])[[1]]
    X <- chkRank.drop.cols(X, kind=rankX.chk, tol = 1e-7)
    X <- checkScaleX(X, ctrl= control)

    list(fr = fr, X = X, reTrms = reTrms, REML = REML, formula = formula)
}


```






```R

formula=Reaction ~ Days + (Days | Subject)
data=sleepstudy
control=lmerControl()
lFormula <- function(formula, data=NULL, REML = TRUE,
                     subset, weights, na.action, offset, contrasts = NULL,
                     control=lmerControl(), ...)
{
    control <- control$checkControl ## this is all we really need
##LL added <<- to make mf and mc globally available   
##LL added return() after mf to return mf 
mf <<- mc <<- match.call()
return()
}
lFormula(formula,data)

RHSForm <- function(formula) {
    formula[[length(formula)]]
}

`RHSForm<-` <- function(formula,value) {
    formula[[length(formula)]] <- value
    formula
}

LHSForm <- function(formula) {
    if (length(formula)==2) formula else formula[-2]
}


expandDoubleVerts<-
function (term) 
{
    expandDoubleVert <- function(term) {
        frml <- formula(paste0("~", deparse(term[[2]])))
        newtrms <- paste0("0+", attr(terms(frml), "term.labels"))
        if (attr(terms(frml), "intercept") != 0) 
            newtrms <- c("1", newtrms)
        as.formula(paste("~(", paste(vapply(newtrms, function(trm) paste0(trm, 
            "|", deparse(term[[3]])), ""), collapse = ")+("), 
            ")"))[[2]]
    }
    if (!is.name(term) && is.language(term)) {
        if (term[[1]] == as.name("(")) {
            term[[2]] <- expandDoubleVerts(term[[2]])
        }
        stopifnot(is.call(term))
        if (term[[1]] == as.name("||")) 
            return(expandDoubleVert(term))
        term[[2]] <- expandDoubleVerts(term[[2]])
        if (length(term) != 2) {
            if (length(term) == 3) 
                term[[3]] <- expandDoubleVerts(term[[3]])
        }
    }
    term
}
term=RHSForm(formula)
>  frml < - formula(paste0("~", deparse(term[[2]])))
> frml
~Days
attr(terms(frml), "term.labels")
[1] "Days"
> attr(terms(formula),"term.labels")
[1] "Days"           "Days | Subject"
>   newtrms < - c("1", newtrms)
> newtrms
[1] "1"      "0+Days"
paste("~(", paste(vapply(newtrms, function(trm) paste0(trm, 
+             "|", deparse(term[[3]])), ""), collapse = ")+("), 
+             ")")
[1] "~( 1|(Days | Subject))+(0+Days|(Days | Subject) )"

as.formula(paste("~(", paste(vapply(newtrms, function(trm) paste0(trm, 
+             "|", deparse(term[[3]])), ""), collapse = ")+("), 
+             ")"))[[2]]
(1 | (Days | Subject)) + (0 + Days | (Days | Subject))
> !is.name(term) && is.language(term)
[1] TRUE
> expandDoubleVerts(RHSForm(formula))
Days + (Days | Subject)
fr.form < - subbars(formula) 
fr.form
Reaction ~ Days + (Days + Subject)

> findbars(RHSForm(formula))
[[1]]
Days | Subject

 m <- match(c("data", "subset", "weights", "na.action", "offset"),
               names(mf), 0)
> m
[1] 3 0 0 0 0
> names(mf)
[1] ""        "formula" "data"   
    mf <- mf[c(1, m)]
    mf$drop.unused.levels <- TRUE
    mf[[1]] <- as.name("model.frame")
> mf
model.frame(data = data, drop.unused.levels = TRUE)

    > fr.form <- subbars(formula) # substitute "|" by "+"
> fr.form
Reaction ~ Days + (Days + Subject)
    environment(fr.form) <- environment(formula)
    for (i in c("weights", "offset")) {
        if (!eval(bquote(missing(x=.(i)))))
            assign(i,get(i,parent.frame()),environment(fr.form))
    }
    mf$formula <- fr.form
##mf extracted the variable needed in formula into a data.frame.
> mf
model.frame(data = data, drop.unused.levels = TRUE, formula = Reaction ~ 
    Days + (Days + Subject))

    fr <- eval(mf, parent.frame())
> head(fr)
  Reaction Days Subject
1 249.5600    0     308
2 258.7047    1     308
3 250.8006    2     308
4 321.4398    3     308
5 356.8519    4     308
6 414.6901    5     308
> class(fr)
[1] "data.frame"

>   attr(fr,"formula") <- formula
>     attr(fr,"offset") <- mf$offset
>  attr(fr,"formula") <- formula
>     attr(fr,"offset") <- mf$offset
>     n <- nrow(fr)
>     ## random effects and terms modules
>     reTrms <- mkReTrms(findbars(RHSForm(formula)), fr)
> class(reTrms)
[1] "list"
> names(reTrms)
[1] "Zt"      "theta"   "Lind"    "Gp"      "lower"   "Lambdat" "flist"  
[8] "cnms"    "Ztlist" 
```

`findbars` will find the random terms 
```R
findbars(RHSForm(formula))
[[1]]
Days | Subject
```

`mkReTrms` will make the random term matrix
[Make-random-terms-(list-of-matrix-)-from-the-form-of-bar:-mkReTrms](https://github.com/lian0090/Learnlmer/wiki/Make-random-terms-(list-of-matrix-)-from-the-form-of-bar:-mkReTrms)

```
> fixedform <- formula
> nobars(RHSForm(fixedform))
Days
> formula
Reaction ~ Days + (Days | Subject)
> nb <- nobars(RHSForm(fixedform))
> nb
Days
> mf
model.frame(data = data, drop.unused.levels = TRUE, formula = Reaction ~ 
    Days)
>  mf$formula <- fixedform
>     ## re-evaluate model frame to extract predvars component
>     fixedfr <- eval(mf, parent.frame())
> class(fixedfr)
[1] "data.frame"
> head(fixedfr)
  Reaction Days
1 249.5600    0
2 258.7047    1
3 250.8006    2
4 321.4398    3
5 356.8519    4
6 414.6901    5

> attr(fixedfr,"terms")
Reaction ~ Days
attr(,"variables")
list(Reaction, Days)
attr(,"factors")
         Days
Reaction    0
Days        1
attr(,"term.labels")
[1] "Days"
attr(,"order")
[1] 1
attr(,"intercept")
[1] 1
attr(,"response")
[1] 1
attr(,".Environment")
<environment: R_GlobalEnv>
attr(,"predvars")
list(Reaction, Days)
attr(,"dataClasses")
 Reaction      Days 
"numeric" "numeric" 

X <- model.matrix(fixedform, fr, contrasts)

if(is.null(rankX.chk <- control[["check.rankX"]]))
        rankX.chk <- eval(formals(lmerControl)[["check.rankX"]])[[1]]

> eval(formals(lmerControl)[["check.rankX"]])[[1]]
[1] "message+drop.cols"
    X <- chkRank.drop.cols(X, kind=rankX.chk, tol = 1e-7)
    X <- checkScaleX(X, ctrl= control)


```

[chkRank.drop.cols: check-ranks-of-X-and-remove-redundant-columns-of-X](https://github.com/lian0090/Learnlmer/wiki/check-ranks-of-X-and-remove-redundant-columns-of-X)