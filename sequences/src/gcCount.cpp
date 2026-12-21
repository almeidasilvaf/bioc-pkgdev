#include <Rcpp.h>
using namespace Rcpp;

// Count the number of G and C in each sequence
// [[Rcpp::export]]
IntegerVector gcCountCpp(CharacterVector x) {
    int n = x.size();
    IntegerVector counts(n);

    for(int i = 0; i < n; i++) {
        std::string s = as<std::string>(x[i]);
        for(char base : s) {
            if(base == 'G' || base == 'C' || base == 'g' || base == 'c') {
                counts[i]++;
            }
        }
    }
    return counts;
}
