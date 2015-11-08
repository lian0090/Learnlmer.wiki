only when combine eval.parent and substitute, we can create something similar like call by reference. 

```R
> f2=function(){e=parent.env(environment());d=5;eval.parent(b<-a+d);b}
> f2()
[1] 9
> b
Error: object 'b' not found
> f2=function(){e=parent.env(environment());d=5;print(environment());print(substitute(b<-a+d));eval.parent(substitute(b<-a+d))}
> f2()
[1] 9
> b
[1] 9

```


use `<-`. Note `b.x` and `b.x<-` are different functions. if you only defined `b.x<-`, you will not find `b.x` function

```
`b.x<-`<-function(x,value){x$b<-value;x}
b.x<-function(x){return(x$b)}
x=list(b=1)
> x
$b
[1] 5

> b.x(x)
[1] 5
```

eval.parent combine with substitute will only change variables  one level above. 
```
updatea<-function(a,b=1){update.aa=function(a,b)eval.parent(substitute(a[["b"]]<-b)); update.aa(a,b);a}
a=list(b=1)
updatea(a,10)
$b
[1] 10

> a
$b
[1] 1
update.aa<-function(a,b)eval.parent(substitute(a[["b"]]<-b))
##list(a=substitute(a),z=z), therfore, eval.parent will evaluate a from the global environment, before evaluation, z will be  replaced by the z in the arguments, therefore, z is evaluated from the local environment of updatea
updatea<-function(a,z){ eval.parent(substitute(update.aa(a,z$b),list(a=quote(a),z=z)));a}
```