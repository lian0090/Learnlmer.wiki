The basic helpers are CAR(), which extracts the first element of the list, and CDR(), which extracts the rest of the list. These can be composed to get CAAR(), CDAR(), CADDR(), CADDDR(), and so on. Corresponding to the getters, R provides setters SETCAR(), SETCDR(), etc.

The following example shows how CAR() and CDR() can pull out pieces of a quoted function call:

```R
library(inline)
#the first element
car <- cfunction(c(x = "ANY"), 'return CAR(x);')
##the rest elements(return list)
cdr <- cfunction(c(x = "ANY"), 'return CDR(x);')
##the first element of the rest element
cadr <- cfunction(c(x = "ANY"), 'return CADR(x);')
##the rest elements-> the rest elements--the first element
caddr <- cfunction(c(x = "ANY"), 'return CADDR(x);')

x <- quote(f<-(a=1,b=2))
# The first element
car(x)
```
