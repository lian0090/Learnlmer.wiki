
```R
lmerControl()
$optimizer
[1] "bobyqa"
 
$restart_edge
[1] TRUE
 
$boundary.tol
[1] 1e-05
 
$calc.derivs
[1] TRUE
 
$use.last.params
[1] FALSE
 
$checkControl
$checkControl$check.nobs.vs.rankZ
[1] "ignore"
 
$checkControl$check.nobs.vs.nlev
[1] "stop"
 
$checkControl$check.nlev.gtreq.5
[1] "ignore"
 
$checkControl$check.nlev.gtr.1
[1] "stop"
 
$checkControl$check.nobs.vs.nRE
[1] "stop"
 
$checkControl$check.rankX
[1] "message+drop.cols"
 
$checkControl$check.scaleX
[1] "warning"
 
$checkControl$check.formula.LHS
[1] "stop"
 
 
$checkConv
$checkConv$check.conv.grad
$checkConv$check.conv.grad$action
[1] "warning"
 
$checkConv$check.conv.grad$tol
[1] 0.002
 
$checkConv$check.conv.grad$relTol
NULL
 
 
$checkConv$check.conv.singular
$checkConv$check.conv.singular$action
[1] "ignore"
 
$checkConv$check.conv.singular$tol
[1] 1e-04
 
 
$checkConv$check.conv.hess
$checkConv$check.conv.hess$action
[1] "warning"
 
$checkConv$check.conv.hess$tol
[1] 1e-06
 
 
 
$optCtrl
list()
 
attr(,"class")
[1] "lmerControl" "merControl" 
```