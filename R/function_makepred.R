
#function to make linear predictions for both growth rate and litter size in response to density

#arguments are model and the category of the model (e.g., bucket)
make_pred <- function(mod, catvar){
  #modname <- deparse(substitute(mod))
  predtab <- as.data.table(ggpredict(mod, terms = c("density_std")))
  predtab[response.level == "growthratestd", response.level := "Growth rate"]
  predtab[response.level == "littersizestd", response.level := "Litter size"]
  predtab[, group := catvar]
  return(predtab)
}
