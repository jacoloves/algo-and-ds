#include <algorithm>
#include <iostream>
#include <utility>
#include <vector>

using namespace std;

int main() {
  int N;
  long long M;
  cin >> N >> M;

  vector<pair<long long, long long>> shops(N);
  for (auto &[a, b] : shops)
    cin >> a >> b;

  sort(shops.begin(), shops.end());

  long long total = 0;

  for (auto [a, b] : shops) {
    long long buy = min(b, M);
    total += a * buy;
    M -= buy;
    if (M == 0)
      break;
  }

  cout << total << endl;
  return 0;
}
