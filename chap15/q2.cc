#include <algorithm>
#include <iostream>
#include <numeric>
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

struct Edge {
  int u, v, w;
};

int count_light_edges(int N, const vector<Edge> &edges, int x) {
  UnionFind uf(N);
  int count = 0;
  for (const auto &e : edges) {
    if (e.w <= x && uf.unite(e.u, e.v))
      ++count;
  }
  return count;
}

int solve(int N, const vector<Edge> &edges) {
  vector<int> weights;
  for (const auto &e : edges)
    weights.push_back(e.w);
  sort(weights.begin(), weights.end());

  int need = (N - 1) / 2 + 1;

  int left = 0, right = (int)weights.size() - 1;
  while (left < right) {
    int mid = (left + right) / 2;
    if (count_light_edges(N, edges, weights[mid]) >= need)
      right = mid;
    else
      left = mid + 1;
  }
  return weights[left];
}

int main() {
  int N, M;
  while (cin >> N >> M && N != 0) {
    vector<Edge> edges(M);
    for (auto &e : edges) {
      cin >> e.u >> e.v >> e.w;
      --e.u;
      --e.v;
    }
    cout << solve(N, edges) << endl;
  }
  return 0;
}
