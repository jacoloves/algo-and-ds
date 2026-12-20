#include <iostream>
#include <vector>

using namespace std;

int main() {
  int N, W;
  cin >> N >> W;
  vector<int> a(N), m(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];
  for (int i = 0; i < N; i++)
    cin >> m[i];

  vector<int> dp(W + 1, -1);
  dp[0] = 0;

  for (int i = 0; i < N; i++) {
    for (int w = 0; w <= W; w++) {
      if (dp[w] >= 0) {
        dp[w] = m[i];
      } else if (w >= a[i] && dp[w - a[i]] > 0) {
        dp[w] = dp[w - a[i]] - 1;
      }
    }
  }

  cout << (dp[W] >= 0 ? "Yes" : "No") << endl;
  return 0;
}
