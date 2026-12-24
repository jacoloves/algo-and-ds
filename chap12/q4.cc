#include <algorithm>
#include <iostream>
#include <vector>
using namespace std;

long long Select(const vector<long long> &a, int k) {
  int n = a.size();
  if (n <= 5) {
    vector<long long> b = a;
    sort(b.begin(), b.end());
    return b[k];
  }

  vector<long long> medians;
  for (int i = 0; i < n; i += 5) {
    vector<long long> g(a.begin() + i, a.begin() + min(i + 5, n));
    sort(g.begin(), g.end());
    medians.push_back(g[g.size() / 2]);
  }

  long long pivot = Select(medians, medians.size() / 2);

  vector<long long> less, greater;
  int equal = 0;
  for (long long x : a) {
    if (x < pivot)
      less.push_back(x);
    else if (x > pivot)
      greater.push_back(x);
    else
      ++equal;
  }

  int L = less.size();
  if (k < L)
    return Select(less, k);
  if (k < L + equal)
    return pivot;
  return Select(greater, k - L - equal);
}

int main() {
  int N, k;
  cin >> N >> k;
  vector<long long> a(N);
  for (auto &x : a)
    cin >> x;

  cout << Select(a, k - 1) << endl;

  return 0;
}
