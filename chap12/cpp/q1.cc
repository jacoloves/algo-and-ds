#include <algorithm>
#include <iostream>
#include <utility>
#include <vector>
using namespace std;

int main() {
  int N;
  cin >> N;

  vector<pair<long long, int>> p(N);
  for (int i = 0; i < N; ++i) {
    cin >> p[i].first;
    p[i].second = i;
  }

  sort(p.begin(), p.end());

  vector<int> rank(N);
  for (int k = 0; k < N; ++k)
    rank[p[k].second] = k;

  for (int i = 0; i < N; ++i) {
    if (i > 0)
      cout << " ";
    cout << rank[i];
  }
  cout << endl;

  return 0;
}
