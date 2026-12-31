
# scale factory because I don't like filling everything out in triplicate
scale_fact <- function(scale_fun, a) {`formals<-`(scale_fun, value = `[[<-`(formals(scale_fun), i = "aesthetics", value = a))}
