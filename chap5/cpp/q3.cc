#include <iostream>
#include <vector>
using namespace std;

int main() {
  int N, W;
  cin >> N >> W;
  vector<int> a(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];

  vector<bool> dp(W + 1, false);
  dp[0] = true;

  for (int i = 0; i < N; i++) {
    for (int w = W; w >= a[i]; w--) {
      if (dp[w - a[i]])
        dp[w] = true;
    }
  }

  int count = 0;
  for (int w = 1; w <= W; w++) {
    if (dp[w])
      count++;
  }

  cout << count << endl;
  return 0;
}
