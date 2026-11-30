#include "lda.h"
#include "lib.h"
using namespace quanteda;
using namespace arma;
using namespace std;
using namespace Rcpp;

// TokensPtr cpp_as_tokens(const arma::sp_mat &mt,
//                         const CharacterVector &types_) {
//
// 	arma::sp_mat data = mt.t();
// 	arma::rowvec len = arma::sum(data, 0).as_dense();
// 	std::size_t M = data.n_cols;
//
// 	Types types = Rcpp::as<Types>(types_);
// 	//auto it = std::find(types.begin(), types.end(), "");
// 	bool padded = types.size() > 0 && types[0] == "";
// 	int offset = padded ? 0L : -1L;
//
// 	Texts texts(M);
// 	for (std::size_t m = 0; m < M; m++) {
// 		texts[m] = Text(len(m));
// 		arma::sp_mat::const_col_iterator it = data.begin_col(m);
// 		arma::sp_mat::const_col_iterator it_end = data.end_col(m);
// 		std::size_t i = 0;
// 		for(; it != it_end; ++it) {
// 			std::size_t w = it.row();
// 			std::size_t F = *it;
// 			for (std::size_t f = 0; f < F; f++) {
// 				texts[m][i] = w + offset;
// 				i++;
// 			}
// 		}
// 	}
//
// 	TokensObj *ptr = new TokensObj(texts, types, true, padded);
// 	return TokensPtr(ptr, true);
// }

// Texts cpp_as_data(const arma::sp_mat &dfm) {
//
// 	arma::sp_mat tmp = dfm.t();
// 	arma::rowvec len = arma::sum(tmp, 0).as_dense();
// 	std::size_t M = tmp.n_cols;
//
// 	Texts texts(M);
// 	for (std::size_t m = 0; m < M; m++) {
// 		texts[m] = Text(len(m));
// 		arma::sp_mat::const_col_iterator it = tmp.begin_col(m);
// 		arma::sp_mat::const_col_iterator it_end = tmp.end_col(m);
// 		std::size_t i = 0;
// 		for(; it != it_end; ++it) {
// 			std::size_t w = it.row();
// 			std::size_t F = *it;
// 			for (std::size_t f = 0; f < F; f++) {
// 				texts[m][i] = w;
// 				i++;
// 			}
// 		}
// 	}
// 	return texts;
// }

// Texts cpp_as_data(const DataPtr &data) {
//
// 	if (data->padded) // zero-based
// 		return data->texts;
//
// 	std::size_t H = data->texts.size();
// 	Texts texts(H);
// 	for (std::size_t h = 0; h < H; h++) {
// 		std::size_t I = texts[h].size();
// 		for (std::size_t i = 0; i < I; i++) {
// 			texts[h][i] = data->texts[h][i] - 1L;
// 		}
// 	}
// 	return texts;
// }

// [[Rcpp::export]]
List cpp_lda(const DataPtr xptr, int k, int max_iter, double min_delta,
             std::vector<double> alpha, std::vector<double> beta, double gamma,
             arma::sp_mat &seeds, arma::sp_mat &words,
             std::vector<bool> &first, double adjust,
             int random, int batch, bool verbose= false, int threads = -1) {

    LDA lda(k, alpha, beta, gamma, max_iter, min_delta, adjust, random, batch, verbose, threads);
    lda.set_data(xptr, first);
    lda.set_fitted(words);

    if (lda.initialize() == 0) {
        bool seeded = arma::accu(seeds) > 0;
        if (seeded) {
            if (seeds.n_cols != lda.nw.col ||  seeds.n_rows != lda.nw.row)
                throw std::invalid_argument("Invalid seed matrix");
            Array nw_ss(seeds);
            Array nwsum_ss(arma::sum(seeds, 0));
            lda.nw += nw_ss; // set pseudo count
            lda.estimate(); // NOTE: initialize with nw_ss
            lda.nwsum += nwsum_ss;
        } else {
            lda.estimate();
        }
    }
    lda.compute_theta();
    lda.compute_phi();

    return List::create(Rcpp::Named("k") = lda.K,
                        Rcpp::Named("max_iter") = lda.max_iter,
                        Rcpp::Named("last_iter") = lda.iter,
                        Rcpp::Named("auto_iter") = (lda.min_delta == 0),
                        Rcpp::Named("adjust_alpha") = lda.adjust,
                        Rcpp::Named("alpha") = as<NumericVector>(wrap(lda.alpha)),
                        Rcpp::Named("beta") = as<NumericVector>(wrap(lda.beta)),
                        Rcpp::Named("epsilon") = as<NumericVector>(wrap(lda.epsilon)),
                        Rcpp::Named("gamma") = lda.gamma,
                        Rcpp::Named("phi") = wrap(lda.phi),
                        Rcpp::Named("theta") = wrap(lda.theta),
                        Rcpp::Named("words") = wrap(lda.nw.to_smat())); // TODO: change to zeta?
}


// [[Rcpp::export]]
DataPtr cpp_as_xptr(const arma::sp_mat &dfm,
                        const CharacterVector &types_) {

	arma::sp_mat data = dfm.t();
	arma::rowvec len = arma::sum(data, 0).as_dense();
	std::size_t H = data.n_cols;

	Types types = Rcpp::as<Types>(types_);
	bool padded = types.size() > 0 && types[0] == "";

	Texts texts(H);
	std::size_t N = 0;
	for (std::size_t h = 0; h < H; h++) {
		Text text(sum(data.col(h)));
		arma::sp_mat::const_col_iterator it = data.begin_col(h);
		arma::sp_mat::const_col_iterator it_end = data.end_col(h);
		int i = 0;
		for(; it != it_end; ++it) {
			int w = it.row();
			int F = *it;
			for (int f = 0; f < F; f++) {
                text[i] = padded ? w : w + 1L;
                i++;
                N++;
			}
		}
		texts[h] = text;
	}

	Data *ptr = new Data(texts, types, N, padded);
	return DataPtr(ptr, true);
}

/***R
library(quanteda)
toks <- tokens(c("a b", "b c .", "d"), remove_punct = TRUE, padding = TRUE)
dfmt <- dfm(toks)
quanteda:::cpp_as_list(seededlda:::cpp_as_tokens(dfmt, featnames(dfmt)))
unclass(toks)

structure(seededlda:::cpp_as_tokens(dfmt, featnames(dfmt)),
		  class = c("tokens_xptr", "tokens"),
		  type = setdiff(featnames(dfmt), ""),
		  docvars = attr(dfmt, "docvars"))

*/

