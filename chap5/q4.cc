#include <algorithm>
#include <iostream>
#include <vector>
using namespace std;

int main() {
  int N, W, k;
  cin >> N >> W >> k;
  vector<int> a(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];

  const int INF = 1 << 29;
  vector<int> dp(W + 1, INF);
  dp[0] = 0;

  for (int i = 0; i < N; i++) {
    for (int w = W; w >= a[i]; w--) {
      dp[w] = min(dp[w], dp[w - dp[i]] + 1);
    }
  }

  cout << (dp[W] <= k ? "Yes" : "No") << endl;
  return 0;
}
