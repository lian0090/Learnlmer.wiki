This is the core engine that transforms formula into matrixes and components recognizable by linear algebra functions. 

Source code is here. 
<a href="https://dl.dropboxusercontent.com/u/13898422/Library/R/lme4/R/modular.R">lFormula in modular.R in lme4</a>

formula=Reaction ~ Days + (Days | Subject); data=sleepstudy;control=lmerControl()

denv is the environment created by data.
`denv < - checkFormulaData(formula,data,checkLHS=(control$check.formula.LHS=="stop"))`


```R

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
    mf <- mf[c(1, m)]
    mf$drop.unused.levels <- TRUE
    mf[[1]] <- as.name("model.frame")
    fr.form <- subbars(formula) # substitute "|" by "+"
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
    fr <- eval(mf, parent.frame())

```