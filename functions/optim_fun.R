optim_fun <- function(pars.cal, to, dat, man_pars, pars_list, input_pars,loss_fun, cores, manure, weights, lower, upper, parscale, penalty_weight, parl, plot){
  
  output <- optim(par = pars.cal, 
               fn = dopar,
               dat = dat,
               to = to, 
               man_pars = man_pars, 
               pars_list = pars_list,
               input_pars = input_pars,
               loss_fun = loss_fun,
               cores = cores,
               manure = manure,
               weights = weights,
               method = 'L-BFGS-B',
               lower = lower,
               upper = upper,
               control = list(reltol = 0.01, factr = 1e7, parscale = parscale),
               penalty_weight = penalty_weight,
               parl = parl,
               plot = plot,
               hessian = TRUE
  )

  return(output = output)
  
}