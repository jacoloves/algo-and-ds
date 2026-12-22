#include <fstream>
#include <iostream>
#include <utility>
#include <vector>
using namespace std;

struct WeightUnionFind {
  vector<int> par, siz;
  vector<long long> diff;

  WeightUnionFind(int n) : par(n, -1), siz(n, 1), diff(n, 0) {}

  int root(int x) {
    if (par[x] == -1)
      return x;
    int r = root(par[x]);
    diff[x] += diff[par[x]];
    par[x] = r;
    return r;
  }

  long long weight(int x) {
    root(x);
    return diff[x];
  }

  bool unite(int x, int y, long long d) {
    int rx = root(x);
    int ry = root(y);

    if (rx == ry)
      return weight(y) - weight(x) == d;

    long long w = d + weight(x) - weight(y);

    if (siz[rx] < siz[ry]) {
      swap(rx, ry);
      w = -w;
    }
    par[ry] = rx;
    diff[ry] = w;
    siz[rx] += siz[ry];
    return true;
  }
};

int main() {
  int N, M;
  cin >> N >> M;

  WeightUnionFind uf(N);
  bool ok = true;

  for (int i = 0; i < M; ++i) {
    int l, r;
    long long d;
    cin >> l >> r >> d;

    if (!uf.unite(l - 1, r - 1, d))
      ok = false;
  }

  cout << (ok ? "Yes" : "No") << endl;

  return 0;
}
