* replace bars in formula by + sign.
```R
fr.form <- subbars(formula)
fr=model.frame(fr.form)
```
* get X
* get Z
* get y
y <- model.response(fr)

Try out an example 
```R
formula=Reaction ~ Days + (Days | Subject)
fr.form <- subbars(formula)
fr=model.frame(fr.form)
model.response(fr)
fixedform <- formula
> nobars(RHSForm(fixedform))
Days
> formula
Reaction ~ Days + (Days | Subject)
> nb <- nobars(RHSForm(fixedform))
```

