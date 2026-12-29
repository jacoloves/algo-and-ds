#include <iostream>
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

  int size(int x) { return siz[root(x)]; }
};

int main() {
  int N, M;
  cin >> N >> M;

  vector<pair<int, int>> edges(M);
  for (auto &[a, b] : edges) {
    cin >> a >> b;
    --a;
    --b;
  }

  vector<pair<int, int>> bridges;

  for (int i = 0; i < M; ++i) {
    UnionFind uf(N);

    for (int j = 0; j < M; ++j) {
      if (j != i)
        uf.unite(edges[j].first, edges[j].second);
    }

    if (uf.size(0) != N)
      bridges.push_back(edges[i]);
  }

  cout << bridges.size() << endl;
  for (auto [a, b] : bridges)
    cout << a + 1 << " " << b + 1 << endl;

  return 0;
}
