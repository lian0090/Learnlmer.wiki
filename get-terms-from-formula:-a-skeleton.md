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
getXyZ=function(formula){
#environment() gives the current environment
#parent.env(environment()) gives the parent of the current environment, in this case, it is the global environment if the function is called from the global environment. 
e=parent.env(environment())
fr.form <- subbars(formula)

fr=model.frame(fr.form,e)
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
#for every element of bar (bari), bari[[3]] will be the variable after the bar. 
Z=lapply(bars,FUN=function(x) eval(x[[3]],fr))
names(Z) <- unlist(lapply(bars, function(x) deparse(x[[3]])))

##get y
y <- model.response(fr)

return(list(Z=Z,X=X,y=y))
}
```

Try an interaction model
```R
formula=Reaction ~  ( 1 | Days:Subject)
```
