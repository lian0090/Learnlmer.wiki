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