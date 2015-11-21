
```R
## get some tests
### example code
```R
pd1<-pdIdent(~sample-1)
pd2<-pdIdent(~dilut-1)
f11<-lme(logDens~sample,Assay,random=pdBlocked(list(pd1,pd2)))
denv=getCall(logDens~sample,random=pdBlocked(list(pd1,pd2)),data=Assay)
attach(denv)
reSt <- reStruct(random, REML = REML, data = NULL)
##getGroupsFormula needs a named list, if the list element is not named, it will return NULL
groups <- getGroupsFormula(reSt)

```

##wheat data
```R
library(nlme)
library(FW)
data(wheat)
wheat.Y$EV=1
wheat.Y=groupedData(y~1|EV,data=wheat.Y)
pd1<-pdSymm(~-1+ENV,data=wheat.Y)
pd2<-pdIdent(~-1+VAR,data=wheat.Y)
#this seems to work.
lm2=lme(y~1,random=list(one=pdBlocked(list(pd1,pd2))))
lm2=lme(y~1,random=list(pdBlocked(list(pd1,pd2))),data=wheat.Y)
Error in getGroups.data.frame(dataMix, groups) : 
  invalid formula for groups


getCall <-
  function(fixed,
       data = sys.frame(sys.parent()),
       random = pdSymm( eval( as.call( fixed[ -2 ] ) ) ),
       correlation = NULL,
       weights = NULL,
       subset,
       method = c("REML", "ML"),
       na.action = na.fail,
       control = list(),
           contrasts = NULL,
           keep.data = TRUE)
{
   Call<-match.call()
   Call[[1]]<-quote(lme.formula)
miss.data <- missing(data) || !is.data.frame(data)
  ## control parameters
  controlvals <- lmeControl()
  if (!missing(control)) {
    controlvals[names(control)] <- control
  }
  ##
  ## checking arguments
  ##
  if (!inherits(fixed, "formula") || length(fixed) != 3) {
    stop("\nfixed-effects model must be a formula of the form \"resp ~ pred\"")
  }
  method <- match.arg(method)
  REML <- method == "REML"
   return(environment())
}

#denv=getCall(y~1,random=list(ENV=pd1),data=wheat.Y)
#lm1=lme(y~1,random=list(ENV=pd1),data=wheat.Y)

denv=getCall(y~1,random=pdBlocked(list(pd1,pd2)),data=wheat.Y)
attach(denv)
reSt <- reStruct(pdBlocked(list(pd1,pd2)), REML = REML, data = wheat.Y)
##getGroupsFormula needs a named list, if the list element is not named, it will return NULL
groups <- getGroupsFormula(reSt)
groups <- getGroupsFormula(reSt)
groups
NULL
corQ <- lmeQ <- 1
lmeSt <- lmeStruct(reStruct = reSt, corStruct = correlation,
		     varStruct = varFunc(weights))
 mfArgs <- list(formula = asOneFormula(formula(lmeSt), fixed, groups),
		 data = data, na.action = na.action)
List of 3
 $ formula  :Class 'formula' length 2 ~ENV + VAR + y
  .. ..- attr(*, ".Environment")=<environment: 0x7fbf44d64e28> 
 $ data     :'data.frame':	2396 obs. of  3 variables:
  ..$ VAR: chr [1:2396] "775" "775" "775" "775" ...
  ..$ ENV: chr [1:2396] "1" "2" "4" "5" ...
  ..$ y  : num [1:2396] 6.17 3.14 2.74 3.26 4.99 ...
 $ na.action:function (object, ...)  
 mfArgs$drop.unused.levels <- TRUE
  dataMix <- do.call("model.frame", mfArgs)
'data.frame':	2396 obs. of  3 variables:
 $ ENV: chr  "1" "2" "4" "5" ...
 $ VAR: chr  "775" "775" "775" "775" ...
 $ y  : num  6.17 3.14 2.74 3.26 4.99 ...
 - attr(*, "terms")=Classes 'terms', 'formula' length 2 ~ENV + VAR + y
  .. ..- attr(*, "variables")= language list(ENV, VAR, y)
  .. ..- attr(*, "factors")= int [1:3, 1:3] 1 0 0 0 1 0 0 0 1
  .. .. ..- attr(*, "dimnames")=List of 2
  .. .. .. ..$ : chr [1:3] "ENV" "VAR" "y"
  .. .. .. ..$ : chr [1:3] "ENV" "VAR" "y"
  .. ..- attr(*, "term.labels")= chr [1:3] "ENV" "VAR" "y"
  .. ..- attr(*, "order")= int [1:3] 1 1 1
  .. ..- attr(*, "intercept")= int 1
  .. ..- attr(*, "response")= int 0
  .. ..- attr(*, ".Environment")=<environment: 0x7fbf44d64e28> 
  .. ..- attr(*, "predvars")= language list(ENV, VAR, y)
  .. ..- attr(*, "dataClasses")= Named chr [1:3] "character" "character" "numeric"
  .. .. ..- attr(*, "names")= chr [1:3] "ENV" "VAR" "y"
 origOrder <- row.names(dataMix)# preserve the original order
str(origOrder)
 chr [1:2396] "1" "2" "3" "4" "5" "6" "7" "8" "9" "10" ...
> for(i in names(contrasts))            # handle contrasts statement
+       contrasts(dataMix[[i]]) = contrasts[[i]]
> i
NULL
>  grps <- getGroups(dataMix, groups)
Error in getGroups.data.frame(dataMix, groups) : 
  'form' can only be a formula, or a list of formulas
object=dataMix
form = formula(object)
grpForm <- getGroupsFormula(form, asList = TRUE, sep = sep)
grpForm
NULL
sep="/"
  if (is.null(grpForm)) {
      ## will use right hand side of form as the group formula
       grpForm <- splitFormula(asOneSidedFormula(form[[length(form)]]),
                               sep = sep)
       names(grpForm) <-
         unlist( lapply( grpForm, function(el) deparse( el[[ length(el) ]] ) ) )
     }
```



##check pdBlocked
```R
value=list(pd1,pd2)
form = NULL
nam = NULL 
data = wheat.Y
pdClass = "pdSymm"
object <- numeric(0)
 class(object) <- c("pdBlocked", "pdMat")
pdConstruct(object, value, form, nam, data, pdClass)
```