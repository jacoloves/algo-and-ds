#include <algorithm>
#include <iostream>
#include <vector>
using namespace std;

int main() {
  int N;
  long long K;
  cin >> N >> K;
  vector<long long> a(N), b(N);
  for (int i = 0; i < N; i++)
    cin >> a[i];
  for (int i = 0; i < N; i++)
    cin >> b[i];

  sort(b.begin(), b.end());

  long long left = 0;
  long long right = *max_element(a.begin(), a.end()) * b[N - 1];
  while (right - left > 1) {
    long long mid = left + (right - left) / 2;

    long long count = 0;
    for (int i = 0; i < N; i++)
      count += upper_bound(b.begin(), b.end(), mid / a[i]) - b.begin();

    if (count >= K)
      right = mid;
    else
      left = mid;
  }

  cout << right << endl;
  return 0;
}
