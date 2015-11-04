* replace bars in formula by + sign.
```R
fr.form <- subbars(formula)
fr=model.frame(fr.form)
```
* get X
* get Z
* get y
```R
y <- model.response(fr)
```

Try out an example 
```R
formula=Reaction ~ Days + (Days | Subject)
fr.form <- subbars(formula)
fr=model.frame(fr.form)
model.response(fr)
fixedform <- formula
RHSForm <- function(formula) {
    formula[[length(formula)]]
}

`RHSForm<-` <- function(formula,value) {
    formula[[length(formula)]] <- value
    formula
}
RHSForm(fixedform) <- if(is.null(nb <- nobars(RHSForm(fixedform)))) 1 else nb
fixedfr <- model.frame(fixedform)
attr(attr(fr,"terms"),"predvars.fixed") <-
        attr(attr(fixedfr,"terms"),"predvars")
    X <- model.matrix(fixedform, fr)

##get Z
bars=findbars(RHSForm(formula))
Z=lapply(bars,FUN=function(x) eval(x[[3]],fr))
names(Z) <- unlist(lapply(bars, function(x) deparse(x[[3]])))
```
