#include <algorithm>
#include <iostream>
#include <set>
#include <utility>
#include <vector>
using namespace std;

int main() {
  int N;
  cin >> N;
  vector<pair<int, int>> red(N), blue(N);
  for (int i = 0; i < N; i++)
    cin >> red[i].first >> red[i].second;
  for (int i = 0; i < N; i++)
    cin >> blue[i].first >> blue[i].second;

  sort(red.begin(), red.end());
  sort(blue.begin(), blue.end());

  multiset<int> ys;
  int count = 0;
  int i = 0;
  for (int j = 0; i < N; j++) {
    while (i < N && red[i].first < blue[j].first) {
      ys.insert(red[i].second);
      i++;
    }

    auto it = ys.lower_bound(blue[j].second);
    if (it == ys.begin())
      continue;
    --it;
    ys.erase(it);
    count++;
  }

  count << count << endl;
  return 0;
}
