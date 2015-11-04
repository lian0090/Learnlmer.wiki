```R
lmer <- function(formula, data=NULL, REML = TRUE,
                 control = lmerControl(), start = NULL,
                 verbose = 0L, subset, weights, na.action, offset,
                 contrasts = NULL, devFunOnly=FALSE,
                 ...)
{
##LL added <<- for mc, so it will be seen from the Global environment     
mc <<- mcout <- match.call()
    missCtrl <- missing(control)
    ## see functions in modular.R for the body ...
    if (!missCtrl && !inherits(control, "lmerControl")) {
        if(!is.list(control)) stop("'control' is not a list; use lmerControl()")
        ## back-compatibility kluge
	warning("passing control as list is deprecated: please use lmerControl() instead",
		immediate.=TRUE)
        control <- do.call(lmerControl, control)
    }
    if (!is.null(list(...)[["family"]])) {
       warning("calling lmer with 'family' is deprecated; please use glmer() instead")
       mc[[1]] <- quote(lme4::glmer)
       if(missCtrl) mc$control <- glmerControl()
       return(eval(mc, parent.frame(1L)))
    }
    mc$control <- control ## update for  back-compatibility kluge

    ## https://github.com/lme4/lme4/issues/50
    ## parse data and formula
    mc[[1]] <- quote(lme4::lFormula)
##LL added <<- for lmod to make it globally available    
lmod <<- eval(mc, parent.frame(1L))  ## parse data and formula
    mcout$formula <- lmod$formula
    lmod$formula <- NULL

    ## create deviance function for covariance parameters (theta)
    devfun <- do.call(mkLmerDevfun,
		      c(lmod,
			list(start=start,verbose=verbose,control=control)))
    if (devFunOnly) return(devfun)
    
    ## optimize deviance function over covariance parameters
    opt <- optimizeLmer(devfun,
                        optimizer=control$optimizer,
                        restart_edge=control$restart_edge,
                        boundary.tol=control$boundary.tol,
                        control=control$optCtrl,
                        verbose=verbose,
                        start=start,
                        calc.derivs=control$calc.derivs,
                        use.last.params=control$use.last.params)
    cc <- checkConv(attr(opt,"derivs"), opt$par,
                    ctrl = control$checkConv,
                    lbound=environment(devfun)$lower)
    mkMerMod(environment(devfun), opt, lmod$reTrms, fr = lmod$fr, mcout,
             lme4conv=cc) ## prepare output
}## { lmer }

lmer(formula=Reaction ~ Days + (Days | Subject), sleep study)
> names(lmod)
[1] "fr"      "X"       "reTrms"  "REML"    "formula"
```
`lmod` is returned by `lFormula` function. in `lmod`, `fr` is the data frame, `X` is the fixed effects, `reTrms` is the random effect terms.

```R
verbose=0
start=NULL
 names(c(lmod, list(start=start,verbose=verbose,control=control)))
[1] "fr"      "X"       "reTrms"  "REML"    "formula" "start"   "verbose"
[8] "control"
devfun <- do.call(mkLmerDevfun,
		      c(lmod,
			list(start=start,verbose=verbose,control=control)))
function (theta) 
.Call(lmer_Deviance, pp$ptr(), resp$ptr(), as.double(theta))
<environment: 0x7fa408e1be68>
```