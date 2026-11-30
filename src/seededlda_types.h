#include <RcppArmadillo.h>

// [[Rcpp::plugins(cpp11)]]
using namespace arma;
using namespace Rcpp;

typedef std::vector<unsigned int> Text;
typedef std::vector<Text> Texts;
typedef std::string Type;
typedef std::vector<Type> Types;

class DataObj {
	public:
	DataObj(Texts texts_, Types types_,
            std::size_t ntoken_ = 0, bool padded_ = false):
			texts(texts_), types(types_),
			ntoken(ntoken_), padded(padded_) {}

	// variables
	Texts texts;
	Types types;
	std::size_t ntoken;
	bool padded;

};

//#include "tokens.h"

typedef XPtr<DataObj> DataPtr;
