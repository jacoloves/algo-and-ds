#include <algorithm>
#include <iostream>
#include <vector>
using namespace std;

int main() {
  int N;
  cin >> N;
  vector<int> a(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];

  vector<int> b = a;
  sort(b.begin(), b.end());

  for (int i = 0; i < N; i++) {
    int rank = lower_bound(b.begin(), b.end(), a[i]) - b.begin();
    if (i > 0)
      cout << " ";
    cout << rank;
  }
  cout << endl;
  return 0;
}
