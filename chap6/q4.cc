#include <iostream>
#include <vector>
using namespace std;

int main() {
  int N, M;
  cin >> N >> M;
  vector<int> a(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];

  long long left = 0, right = (long long)a[N - 1] + 1;
  while (right - left > 1) {
    long long mid = left + (right - left) / 2;

    int count = 1;
    int last = a[0];
    for (int i = 1; i < N; i++) {
      if (a[i] - last >= mid) {
        count++;
        last = a[i];
      }
    }

    if (count >= M)
      left = mid;
    else
      right = mid;
  }

  cout << left << endl;
  return 0;
}
