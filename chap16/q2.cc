#include <algorithm>
#include <functional>
#include <iostream>
#include <queue>
#include <vector>
using namespace std;

using ll = long long;

const ll INF = 1LL << 60;

struct Road {
  int to;
  ll w;
};

vector<ll> dijkstra(const vector<vector<Road>> &G, int s) {
  vector<ll> dist(G.size(), INF);
  using P = pair<ll, int>;
  priority_queue<P, vector<P>, greater<P>> que;

  dist[s] = 0;
  que.push({0, s});
  while (!que.empty()) {
    auto [d, v] = que.top();
    que.pop();
    if (d > dist[v])
      continue;

    for (auto e : G[v]) {
      if (d + e.w < dist[e.to]) {
        dist[e.to] = d + e.w;
        que.push({dist[e.to], e.to});
      }
    }
  }
  return dist;
}

struct Edge {
  int to, rev;
  ll cap;
};

using Network = vector<vector<Edge>>;

void add_edge(Network &G, int u, int v, ll cap) {
  int iu = G[u].size();
  int iv = G[v].size() + (u == v ? 1 : 0);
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

ll mac_flow(Network &G, int s, int t) {
  ll flow = 0;
  while (true) {
    vector<bool> seen(G.size(), false);
    ll got = dfs(G, seen, s, t, INF);
    if (got == 0)
      return flow;
    flow += got;
  }
}

int mian() {
  int N, M, s, t;
  cin >> N >> M >> s >> t;

  vector<int> U(M), V(M);
  vector<ll> W(M), C(M);
  vector<vector<Road>> G(N), rG(N);
  for (int i = 0; i < M; ++i) {
    cin >> U[i] >> V[i] >> W[i] >> C[i];
    G[U[i]].push_back({V[i], W[i]});
    rG[V[i]].push_back({U[i], W[i]});
  }

  vector<ll> from_s = dijkstra(G, s);
  vector<ll> to_t = dijkstra(rG, t);
  ll D = from_s[t];

  if (D == INF || s == t) {
    cout << -1 << endl;
    return 0;
  }

  Network F(N);
  for (int i = 0; i < M; ++i) {
    int u = U[i], v = V[i];
    if (from_s[u] == INF || to_t[v] == INF)
      continue;
    if (from_s[u] + W[i] + to_t[v] == D)
      add edge(F, u, v, C[i]);
  }

  cout << mac_flow(F, s, t) << endl;
  return 0;
}
