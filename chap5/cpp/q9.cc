#include <algorithm>
#include <iostream>
#include <vector>
using namespace std;

int main() {
  int N;
  cin >> N;
  vector<long long> a(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];

  vector<long long> pre(N + 1, 0);
  for (int i = 0; i < N; i++)
    pre[i + 1] = pre[i] + a[i];

  const long long INF = 1LL << 60;
  vector<vector<long long>> dp(N + 1, vector<long long>(N + 1, INF));
  for (int l = 0; l < N; l++)
    dp[l][l + 1] = 0;

  for (int len = 2; len <= N; len++) {
    for (int l = 0; l + len <= N; l++) {
      int r = l + len;
      for (int k = l + 1; k < r; k++) {
        dp[l][r] = min(dp[l][r], dp[l][k] + dp[k][r]);
      }
      dp[l][r] += pre[r] - pre[l];
    }
  }

  cout << dp[0][N] << endl;
  return 0;
}
