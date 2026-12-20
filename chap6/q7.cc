#include <iostream>
#include <vector>
using namespace std;

int main() {
  int N;
  cin >> N;
  vector<long long> pre(N + 1, 0);
  for (int i = 0; i < N; i++) {
    long long a;
    cin >> a;
    pre[i + 1] = pre[i] + a;
  }

  long long k = (long long)N * (N + 1) / 2 / 2 + 1;

  long long left = -1, right = pre[N];
  while (right - left > 1) {
    long long mid = left + (right - left) / 2;
    long long count = 0;
    int r = 0;
    for (int l = 0; l < N; l++) {
      while (r < N && pre[r + 1] - pre[l] <= mid)
        r++;
      count += r - l;
    }

    if (count >= k)
      right = mid;
    else
      left = mid;
  }

  cout << right << endl;
  return 0;
}
