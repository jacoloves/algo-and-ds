#include <iostream>
#include <string>
using namespace std;

int main() {
  string s;
  cin >> s;
  int n = s.size();

  long long total = 0;

  for (int mask = 0; mask < (1 << (n - 1)); mask++) {
    long long cur = 0;

    for (int i = 0; i < n; i++) {
      cur = cur * 10 + (s[i] - '0');

      if (i < n - 1 && ((mask >> i) & 1)) {
        total += cur;
        cur = 0;
      }
    }
    total += cur;
  }

  cout << total << endl;
  return 0;
}
