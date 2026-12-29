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

  int min1 = min(a[0], a[1]);
  int min2 = max(a[0], a[1]);

  for (int i = 2; i < N; ++i) {
    if (a[i] < min1) {
      min2 = min1;
      min1 = a[i];
    } else if (a[i] < min2) {
      min2 = a[i];
    }
  }

  cout << min2 << endl;
}
