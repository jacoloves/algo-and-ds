#include <iostream>
#include <map>
#include <utility>
#include <vector>
using namespace std;

struct UnionFind {
  vector<int> par, siz;

  UnionFind(int n) : par(n, -1), siz(n, 1) {}

  int root(int x) {
    if (par[x] == -1)
      return x;
    return par[x] = root(par[x]);
  }

  void unite(int x, int y) {
    x = root(x);
    y = root(y);
    if (x == y)
      return;
    if (siz[x] < siz[y])
      swap(x, y);
    par[y] = x;
    siz[x] += siz[y];
  }
};

int main() {
  int N, K, L;
  cin >> N >> K >> L;

  UnionFind road(N), rail(N);

  for (int i = 0; i < K; ++i) {
    int p, q;
    cin >> p >> q;
    road.unite(p - 1, q - 1);
  }
  for (int i = 0; i < L; ++i) {
    int r, s;
    cin >> r >> s;
    rail.unite(r - 1, s - 1);
  }

  vector<pair<int, int>> key(N);
  map<pair<int, int>, int> count;

  for (int i = 0; i < N; ++i) {
    key[i] = {road.root(i), rail.root(i)};
    ++count[key[i]];
  }

  for (int i = 0; i < N; ++i) {
    if (i > 0)
      cout << " ";
    cout << count[key[i]];
  }
  cout << endl;

  return 0;
}
