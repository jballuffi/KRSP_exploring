

#function to get posterior predictions from models. Used for ellipse figures

#arguments: mod = model, catvar = category of model (value)
get_post <- function(mod, catvar){
  gr <- posterior_predict(mod, resp = "growthratestd")
  ls <- posterior_predict(mod, resp = "littersizestd")
  joint <- data.frame(
    gr = rowMeans(gr),
    ls = rowMeans(ls),
    Treatment = catvar)
  return(joint)
}

#example: post_lowd <- get_post(low_dens_mod, "low")

