#include <iostream>
#include <numeric>
#include <utility>
using namespace std;

using ll = long long;

const ll B = 64;

ll Phi(long long m) {
  ll res = m;

  for (ll p = 2; p * p <= m; ++p) {
    if (m % p != 0)
      continue;
    while (m % p == 0)
      m /= p;
    res -= res / p;
  }
  if (m > 1)
    res -= res / m;
  return res;
}

ll PowMod(ll a, ll n, ll m) {
  ll res = 1 % m;
  a %= m;
  while (n > 0) {
    if (n & 1)
      res = res * a % m;
    a = a * a % m;
    n >>= 1;
  }
  return res;
}

ll InvMod(ll a, ll m) {
  ll b = m, u = 1, v = 0;
  while (b != 0) {
    ll t = a / b;
    a -= t * b;
    swap(a, b);
    u -= t * v;
    swap(u, v);
  }
  return (u % m + m) % m;
}

ll Solve(ll a, ll m) {
  if (m == 1)
    return B;

  ll p = Phi(m);
  ll y = Solve(a, p);
  ll r = PowMod(y, y, m);

  ll g = gcd(m, p);
  ll q = p / g;
  ll diff = ((y - r) / g % q + q) % q;
  ll t = diff * InvMod(m / g % q, q) % q;

  ll x = r + m * t;
  ll l = m * q;
  while (x < B)
    x += l;
  return x;
}

int main() {
  int T;
  cin >> T;
  while (T--) {
    ll a, m;
    cin >> a >> m;
    cout << Solve(a, m) << "\n";
  }

  return 0;
}
