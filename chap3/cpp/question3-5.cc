#include <iostream>
#include <vector>
using namespace std;

bool allEven(const vector<int> &a) {
  for (int x : a) {
    if (x % 2 != 0)
      return false;
  }
  return true;
}

int main() {
  int n;
  cin >> n;
  vector<int> a(n);
  for (int i = 0; i < n; i++)
    cin >> a[i];

  int count = 0;
  while (allEven(a)) {
    for (int &x : a)
      x /= 2;
    count++;
  }

  cout << count << endl;
  return 0;
}
