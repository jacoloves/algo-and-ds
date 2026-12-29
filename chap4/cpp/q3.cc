#include <cmath>
#include <iostream>
#include <vector>
using namespace std;

long long fib_closed(int N) {
  double s5 = sqrt(5.0);
  double phi = (1.0 + s5) / 2.0;
  double psi = (1.0 - s5) / 2.0;
  return llround((pow(phi, N) - pow(psi, N)) / s5);
}

int main() {
  const int MAX_N = 70;

  vector<long long> F(MAX_N + 1);
  F[0] = 0, F[1] = 1;
  for (int N = 2; N <= MAX_N; ++N)
    F[N] = F[N - 1] + F[N - 2];

  int mismatch = 0;
  for (int N = 0; N <= MAX_N; ++N) {
    if (fib_closed(N) != F[N]) {
      cout << N << " 項目で不一致: " << fib_closed(N) << " vs " << F[N] << endl;
      ++mismatch;
    }
  }

  cout << "不一致の個数: " << mismatch << endl;
}
