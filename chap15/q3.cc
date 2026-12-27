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
    return par[x] = root(par[x])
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

struct Result {
  int count;
  long long total;
  vector<int> used;
};

Result kruskal(int N, const vector<Edge> &edges, const vector<int> &order,
               int skip) {
  UnionFind uf(N);
  Result res{0, 0, {}};

  for (int i : order) {
    if (i == skip)
      continue;

    if (uf.unite(edges[i].u, edges[i].v)) {
      ++res.count;
      res.total += edges[i].w;
      res.used.push_back(i);
    }
  }
  return res;
}

int main() {
  int N, M;
  cin >> N >> M;

  vector<Edge> edges(M);
  for (auto &e : edges) {
    cin >> e.u >> e.v >> e.w;
    --e.u;
    --e.v;
  }

  vector<int> order(M);
  iota(order.begin(), order.end(), 0);
  stable_sort(order.begin(), order.end(),
              [&](int a, int b) { return edges[a].w < edges[b].w; })

      Result mst = kruskal(N, edges, order, -1);

  vector<int> essential;
  for (int i : mst.used) {
    Result other = kruskal(N, edges, order, i);

    if (other.count < N - 1 || other.total > mst.total)
      essential.push_back(i);
  }

  sort(essential.begin(), essential.end());
  long long sum = 0;
  for (int i : essential)
    sum += edges[i].w;

  cout << essential.size() << " " << sum << endl;
  for (int i : essential)
    cout << edges[i].u + 1 << " " << edges[i].v + 1 << " " << edges[i].w
         << endl;
  return 0;
}
