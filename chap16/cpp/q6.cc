#include <algorithm>
#include <iostream>
#include <vector>
using namespace std;

using ll = long long;

const ll INF = 1LL << 60;

struct Edge {
  int to, rev;
  ll cap;
};

using Network = vector<vector<Edge>>;

void add_edge(Network &G, int u, int v, ll cap) {
  int iu = G[u].size();
  int iv = G[v].size();
  G[u].push_back({v, iv, cap});
  G[v].push_back({u, iu, 0});
}

ll dfs(Network &G, vector<bool> &seen, int v, int t, ll f) {
  if (v == t)
    return f;

  seen[v] = true;
  for (auto &e : G[v]) {
    if (seen[e.to] || e.cap == 0)
      continue;

    ll got = dfs(G, seen, e.to, t, min(f, e.cap));
    if (got > 0) {
      e.cap -= got;
      G[e.to][e.rev].cap += got;
      return got;
    }
  }
  return 0;
}

ll max_flow(Network &G, int s, int t) {
  ll flow = 0;
  while (true) {
    vector<bool> seen(G.size(), false);
    ll got = dfs(G, seen, s, t, INF);
    if (got == 0)
      return flow;
    flow += got;
  }
}

int main() {
  int N;
  cin >> N;

  const int s = 0, t = N + 1;
  Network G(N + 2);

  ll positive_sum = 0;
  for (int i = 1; i <= N; ++i) {
    ll a;
    cin >> a;
    if (a > 0) {
      positive_sum += a;
      add_edge(G, i, t, a);
    } else {
      add_edge(G, s, i, -a);
    }
  }

  for (int i = 1; i <= N; ++i) {
    for (int j = 2 * i; j <= N; j += i)
      add_edge(G, i, j, INF);
  }

  cout << positive_sum - max_flow(G, s, t) << endl;
  return 0;
}
