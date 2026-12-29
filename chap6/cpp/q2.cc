#include <algorithm>
#include <iostream>
#include <vector>

using namespace std;

int main() {
  int N;
  cin >> N;
  vector<int> a(N), b(N), c(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];
  for (int i = 0; i < N; i++)
    cin >> b[i];
  for (int i = 0; i < N; i++)
    cin >> c[i];

  sort(a.begin(), a.end());
  sort(c.begin(), c.end());

  long long total = 0;
  for (int j = 0; j < N; j++) {
    long long x = lower_bound(a.begin(), a.end(), b[j]) - a.begin();
    long long y = c.end() - upper_bound(c.begin(), c.end(), b[j]);
    total += x * y;
  }

  cout << total << endl;
  return 0;
}
