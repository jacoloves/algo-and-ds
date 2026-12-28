#include <iostream>
#include <numeric>
#include <vector>

using namespace std;

struct Edge {
  int to, rev, cap;
};

using Graph = vector<vector<Edge>>;

void add_edge(Graph &G, int u, int v) {
  int iu = G[u].size();
  int iv = G[v].size();
  G[u].push_back({v, iv, 1});
  G[v].push_back({u, iu, 0});
}

bool dfs(Graph &G, vector<bool> &seen, int v, int t) {
  if (v == t)
    return true;

  seen[v] = true;
  for (auto &e : G[v]) {
    if (seen[e.to] || e.cap == 0)
      continue;

    if (dfs(G, seen, e.to, t)) {
      --e.cap;
      ++G[e.to][e.rev].cap;
      return true;
    }
  }
  return false;
}

int main() {
  int N, M;
  cin >> N >> M;

  vector<int> a(N), b(M);
  for (int i = 0; i < N; ++i)
    cin >> a[i];
  for (int j = 0; j < M; ++j)
    cin >> b[j];

  const int s = N + M, t = N + M + 1;
  Graph G(N + M + 2);

  for (int i = 0; i < N; ++i)
    add_edge(G, s, i);

  for (int j = 0; j < M; ++j)
    add_edge(G, N + j, t);

  for (int i = 0; i < N; ++i) {
    for (int j = 0; j < M; ++j) {
      if (gcd(a[i], b[i]) > 1)
        add_edge(G, i, N + j);
    }
  }

  int pairs = 0;
  while (true) {
    vector<bool> seen(N + M + 2, false);
    if (!dfs(G, seen, s, t))
      break;
    ++pairs;
  }

  cout << pairs << endl;
  return 0;
}
