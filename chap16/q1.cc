#include <iostream>
#include <vector>
using namespace std;

struct Edge {
  int to, rev, cap;
};

using Graph = vector<vector<Edge>>;

void add_edge(Graph &G, int a, int b, int cap_ab, int cap_ba) {
  int ia = G[a].size();
  int ib = G[b].size();
  G[a].push_back({b, ib, cap_ab});
  G[b].push_back({a, ia, cap_ba});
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
  int N, M, E;
  cin >> N >> M >> E;

  const int s = 0, T = N;
  Graph G(N + 1);

  for (int i = 0; i < M; ++i) {
    int p;
    cin >> p;
    add_edge(G, p, T, 1, 0);
  }

  for (int i = 0; i < E; ++i) {
    int a, b;
    cin >> a >> b;
    add_edge(G, a, b, 1, 1);
  }

  int flow = 0;
  while (true) {
    vector<bool> seen(N + 1, false);
    if (!dfs(G, seen, s, T))
      break;
    ++flow;
  }

  cout << flow << endl;
  return 0;
}
