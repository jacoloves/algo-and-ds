#include <iostream>
#include <vector>
using namespace std;

ina main() {
  int N, W;
  cin >> N >> W;
  vector<int> a(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];

  vector<bool> dp(W + 1, false);
  dp[0] = true;

  for (int i = 0; i < N; i++) {
    for (int w = a[i]; w <= W; w++) {
      if (dp[w - a[i]])
        dp[w] = true;
    }
  }

  cout << (dp[W] ? "Yes" : "No") << endl;
  return 0;
}
