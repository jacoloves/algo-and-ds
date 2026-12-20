#include <cmath>
#include <cstdio>
#include <iostream>
using namespace std;

int main() {
  double A, B, C;
  cin >> A >> B >> C;

  const double PI = acos(-1.0);
  double low = 0, high = (100 + B) / A;
  for (int i = 0; i < 100; i++) {
    double mid = (low + high) / 2;
    if (A * mid + B * sin(C * mid * PI) < 100)
      low = mid;
    else
      high = mid;
  }

  printf("%.12f\n", high);
  return 0;
}
