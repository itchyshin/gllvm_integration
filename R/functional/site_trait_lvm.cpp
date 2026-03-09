#include <TMB.hpp>

template<class Type>
Type objective_function<Type>::operator() ()
{
  using namespace density;
  
  // -----------------------------
  // DATA
  // -----------------------------
  DATA_VECTOR(y);                 // length Nobs
  DATA_IVECTOR(site_id);          // length Nobs, 0...(nsite-1)
  DATA_IVECTOR(species_id);       // length Nobs, 0...(nspp-1)
  DATA_IVECTOR(trait_id);         // length Nobs, 0...(ntrait-1)
  
  DATA_MATRIX(X);                 // Nobs x p : fixed-effect design
  DATA_INTEGER(nsite);
  DATA_INTEGER(nspp);
  DATA_INTEGER(ntrait);
  DATA_INTEGER(k_site);           // site latent dimension
  DATA_INTEGER(k_spp);            // species latent dimension
  
  // -----------------------------
  // PARAMETERS
  // -----------------------------
  PARAMETER_MATRIX(B);            // p x ntrait : trait-specific fixed effects
  
  PARAMETER_MATRIX(Z_site);       // nsite x k_site : site latent scores
  PARAMETER_MATRIX(L_site);       // ntrait x k_site : site loadings
  
  PARAMETER_MATRIX(Z_spp);        // nspp x k_spp : species latent scores
  PARAMETER_MATRIX(L_spp);        // ntrait x k_spp : species loadings
  
  PARAMETER_VECTOR(log_sigma_e);  // residual SD per trait
  
  // -----------------------------
  // OPTIONAL: report fitted pieces
  // -----------------------------
  int Nobs = y.size();
  Type nll = 0.0;
  
  // Priors / penalties for latent scores
  for(int s = 0; s < nsite; s++){
    for(int k = 0; k < k_site; k++){
      nll -= dnorm(Z_site(s,k), Type(0), Type(1), true);
    }
  }
  
  for(int i = 0; i < nspp; i++){
    for(int k = 0; k < k_spp; k++){
      nll -= dnorm(Z_spp(i,k), Type(0), Type(1), true);
    }
  }
  
  // Weak priors on loadings to regularize
  for(int t = 0; t < ntrait; t++){
    for(int k = 0; k < k_site; k++){
      nll -= dnorm(L_site(t,k), Type(0), Type(1), true);
    }
    for(int k = 0; k < k_spp; k++){
      nll -= dnorm(L_spp(t,k), Type(0), Type(1), true);
    }
  }
  
  // Likelihood
  vector<Type> eta(Nobs);
  for(int n = 0; n < Nobs; n++){
    int s = site_id(n);
    int i = species_id(n);
    int t = trait_id(n);
    
    Type mu = 0.0;
    for(int j = 0; j < X.cols(); j++){
      mu += X(n,j) * B(j,t);
    }
    
    Type site_part = 0.0;
    for(int k = 0; k < k_site; k++){
      site_part += Z_site(s,k) * L_site(t,k);
    }
    
    Type spp_part = 0.0;
    for(int k = 0; k < k_spp; k++){
      spp_part += Z_spp(i,k) * L_spp(t,k);
    }
    
    eta(n) = mu + site_part + spp_part;
    nll -= dnorm(y(n), eta(n), exp(log_sigma_e(t)), true);
  }
  
  ADREPORT(eta);
  ADREPORT(B);
  ADREPORT(L_site);
  ADREPORT(L_spp);
  ADREPORT(exp(log_sigma_e));
  
  return nll;
}
