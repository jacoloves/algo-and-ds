#include <algorithm>
#include <cstdio>
#include <iostream>
#include <vector>
using namespace std;

int main() {
  int N, M;
  cin >> N >> M;
  vector<int> a(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];

  vector<long long> pre(N + 1, 0);
  for (int i = 0; i < N; i++)
    pre[i + 1] = pre[i] + a[i];

  const double NEG = -1e18;
  vector<vector<double>> dp(M + 1, vector<double>(N + 1, NEG));
  dp[0][0] = 0;

  for (int k = 1; k <= M; k++) {
    for (int i = 1; i <= N; i++) {
      for (int j = 0; j < i; j++) {
        if (dp[k - 1][j] < NEG / 2)
          continue;
        double avg = (double)(pre[i] - pre[j]) / (i - j);
        dp[k][i] = max(dp[k][i], dp[k - 1][j] + avg);
      }
    }
  }

  printf("%.10f\n", dp[M][N]);
  return 0;
}
