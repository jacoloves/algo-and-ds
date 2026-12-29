#include <cmath>
#include <iostream>
#include <vector>

using namespace std;

long long cnt = 0;

long long fibo(int N) {
  ++cnt;
  if (N == 0)
    return 0;
  if (N == 1)
    return 1;
  return fibo(N - 1) + fibo(N - 2);
}

int main() {
  const int MAX_N = 35;
  double phi = (1.0 + sqrt(5.0)) / 2.0;

  vector<long long> F(MAX_N + 2);
  F[0] = 0, F[1] = 1;
  for (int i = 2; i <= MAX_N + 1; ++i)
    F[i] = F[i - 1] + F[i - 2];

  for (int N = 0; N <= MAX_N; ++N) {
    cnt = 0;
    fibo(N);
    bool ok = (cnt == 2 * F[N + 1] - 1);
    cout << N << " 項目: 呼び出し " << cnt
         << " 回, 式との一致=" << (ok ? "OK" : "NG")
         << ", C/phi^N=" << cnt / pow(phi, N) << endl;
  }
}
