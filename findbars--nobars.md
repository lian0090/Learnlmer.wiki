```R

 findbars
function (term) 
{
    fb <- function(term) {
        if (is.name(term) || !is.language(term)) 
            return(NULL)
        if (term[[1]] == as.name("(")) 
            return(fb(term[[2]]))
        stopifnot(is.call(term))
        if (term[[1]] == as.name("|")) 
            return(term)
        if (length(term) == 2) 
            return(fb(term[[2]]))
        c(fb(term[[2]]), fb(term[[3]]))
    }
    expandSlash <- function(bb) {
        makeInteraction <- function(x) {
            if (length(x) < 2) 
                return(x)
            trm1 <- makeInteraction(x[[1]])
            trm11 <- if (is.list(trm1)) 
                trm1[[1]]
            else trm1
            list(substitute(foo:bar, list(foo = x[[2]], bar = trm11)), 
                trm1)
        }
        slashTerms <- function(x) {
            if (!("/" %in% all.names(x))) 
                return(x)
            if (x[[1]] != as.name("/")) 
                stop("unparseable formula for grouping factor")
            list(slashTerms(x[[2]]), slashTerms(x[[3]]))
        }
        if (!is.list(bb)) 
            expandSlash(list(bb))
        else unlist(lapply(bb, function(x) {
            if (length(x) > 2 && is.list(trms <- slashTerms(x[[3]]))) 
                lapply(unlist(makeInteraction(trms)), function(trm) substitute(foo | 
                  bar, list(foo = x[[2]], bar = trm)))
            else x
        }))
    }
    modterm <- expandDoubleVerts(if (is(term, "formula")) 
        term[[length(term)]]
    else term)
    expandSlash(fb(modterm))
}


 nobars
function (term) 
{
    if (!any(c("|", "||") %in% all.names(term))) 
        return(term)
    if (is.call(term) && term[[1]] == as.name("|")) 
        return(NULL)
    if (is.call(term) && term[[1]] == as.name("||")) 
        return(NULL)
    if (length(term) == 2) {
        nb <- nobars(term[[2]])
        if (is.null(nb)) 
            return(NULL)
        term[[2]] <- nb
        return(term)
    }
    nb2 <- nobars(term[[2]])
    nb3 <- nobars(term[[3]])
    if (is.null(nb2)) 
        return(nb3)
    if (is.null(nb3)) 
        return(nb2)
    term[[2]] <- nb2
    term[[3]] <- nb3
    term
}


```

```R
##LL's function
##find all the terms, (replace random terms as the fixed terms)
termsSubbar <- function(term) {
	if (term[[1]] == as.name("~")) 
		term = term[[length(term)]]

	fft = function(term) {
		#give a right hand side term
		if(length(term)>1){
		if (term[[1]] == as.name("+")) {
			return(c(fft(term[[2]]), fft(term[[3]])))
		} else {
			if (term[[1]] == as.name("(")) 
				return(fft(term[[2]]))
			if (term[[1]] == as.name("|")) 
				return(term[[3]])
			return(term)
		}
	}else{
		return(term)
	}
	}
	

	term = fft(term)
	if (!is.list(term)) {
		term = list(term)
	}
	return(term)
}

##test it
term=~(1|M)+(1|M:E)+(1|E^2)
termsSubbar(term)
term=~(1|E)+E
termsSubbar(term)
term=~(1|ME)+M:E
termsSubbar(term)

```

##find all terms as they are. (random as random,fixed as fixed, but as a list of terms )
```R
findterms<- function(term) {
	if (term[[1]] == as.name("~")) 
		term = term[[length(term)]]

	fft = function(term) {
		#give a right hand side term
		if(length(term)>1){
		if (term[[1]] == as.name("+")) {
			return(c(fft(term[[2]]), fft(term[[3]])))
		} else {
			
			return(term)
		}
	}else{
		return(term)
	}
	}
	

	term = fft(term)
	if (!is.list(term)) {
		term = list(term)
	}
	return(term)
}


```