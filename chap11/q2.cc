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
    return par[x] = root(par[x]) :
  }

  bool unite(int x, int y) {
    x = root(x);
    y = root(y);
    if (x == y)
      return false;
    if (siz[x] < siz[y])
      swap(x, y);
    par[y] = x;
    siz[x] += siz[y];
    return true;
  }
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

  UnionFind uf(N);
  int componets = N;
  vector<int> ans(M);

  for (int i = M - 1; i >= 0; --i) {
    ans[i] = componets;

    if (uf.unite(edges[i].first, edges[i].second))
      --componets;
  }

  for (int x : ans)
    cout << x << "\n";

  return 0;
}
