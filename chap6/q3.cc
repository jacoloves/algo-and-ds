#include <algorithm>
#include <iostream>
#include <vector>
using namespace std;

int main() {
  int N;
  long long M;
  cin >> N >> M;
  vector<long long> a(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];

  vector<long long> sums;
  for (int i = 0; i < N; i++)
    for (int j = i; j < N; j++)
      sums.push_back(a[i] + a[j]);
  sort(sums.begin(), sums.end());

  long long best = 0;
  for (long long s : sums) {
    auto iter = upper_bound(sums.begin(), sums.end(), M - s);
    if (iter == sums.begin())
      continue;
    --iter;
    best = max(best, s + *iter);
  }

  cout << best << endl;
  return 0;
}
