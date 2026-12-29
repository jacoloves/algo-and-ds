#include <algorithm>
#include <iostream>
#include <vector>
using namespace std;

int main() {
  int N;
  cin >> N;
  vector<int> a(N);
  for (int i = 0; i < N; ++i)
    cin >> a[i];

  int min_value = a[0];
  int max_value = a[0];

  for (int i = 1; i < N; ++i) {
    min_value = min(min_value, a[i]);
    max_value = max(max_value, a[i]);
  }

  cout << max_value - min_value << endl;
}
