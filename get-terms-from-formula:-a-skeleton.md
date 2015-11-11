* environment
model.frame takes formula and data as parameters
To get model.frame from formula, the terms is first searched in data, then in the environment of the formula, then in the calling environment of model.frame. 

model.matrix uses model.frame to get the matrix. If model.frame is not supplied, it will call model.frame first

Example
```R
y=c(1:10)
X=rep(c(0.2,0.3,0.4,0.5,0.7),each=2)
set.seed(1); dat=data.frame(y=rnorm(10))
formula.dat=formula.global=~y+X
environment(formula.dat)=list2env(dat)
> model.matrix(formula.dat)
   (Intercept)          y   X
1            1 -0.6264538 0.2
2            1  0.1836433 0.2
3            1 -0.8356286 0.3
4            1  1.5952808 0.3
5            1  0.3295078 0.4
6            1 -0.8204684 0.4
7            1  0.4874291 0.5
8            1  0.7383247 0.5
9            1  0.5757814 0.7
10           1 -0.3053884 0.7
attr(,"assign")
[1] 0 1 2
> model.matrix(formula.global)
   (Intercept)  y   X
1            1  1 0.2
2            1  2 0.2
3            1  3 0.3
4            1  4 0.3
5            1  5 0.4
6            1  6 0.4
7            1  7 0.5
8            1  8 0.5
9            1  9 0.7
10           1 10 0.7
attr(,"assign")
[1] 0 1 2

```
From the above example we can see that X is not in the environment created by dat, therefore, the global environment is searched for X  with `model.matrix(formula.dat)`. Since `y` is in the environment created by dat, `model.matrix(formula.dat)` searched the dat environment first for y. That's y is different from the second calling of model.matrix.

However, if both data is NULL and the environment of formula is NULL, model.matrix will not be able to find any terms.
```R
> environment(formula.dat)=NULL
> model.matrix(formula.dat)
Error in eval(expr, envir, enclos) : object 'y' not found
> dat=list(a=1)
>denv=list2env(dat)
> environment(formula.dat)=denv
> ls(environment(formula.dat))
[1] "a"
> y=c(1:10)
> model.matrix(formula.dat)
   (Intercept)  y   X
1            1  1 0.2
2            1  2 0.2
3            1  3 0.3
4            1  4 0.3
5            1  5 0.4
6            1  6 0.4
7            1  7 0.5
8            1  8 0.5
9            1  9 0.7
10           1 10 0.7


> environment(formula.dat)=NULL
> model.matrix(formula.dat,data=denv)
   (Intercept)  y   X
1            1  1 0.2
2            1  2 0.2
3            1  3 0.3
4            1  4 0.3
5            1  5 0.4
6            1  6 0.4
7            1  7 0.5
8            1  8 0.5
9            1  9 0.7
10           1 10 0.7
attr(,"assign")
[1] 0 1 2

```
From the above example, we can see that as long as the environment of formula or data is not NULL, data.frame will be able to trace back to the global environment. 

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