#include <algorithm>
#include <iostream>
using namespace std;

int main() {
  long long k, n;
  cin >> k >> n;

  long long m = min(k, n);
  long long count = 0;

  for (long long x = 0; x <= m; x++) {
    for (long long y = 0; y <= m; y++) {
      long long z = n - x - y;
      if (0 <= z && z <= k)
        count++;
    }
  }

  cout << count << endl;
  return 0;
}
