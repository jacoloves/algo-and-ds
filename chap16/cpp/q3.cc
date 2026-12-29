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

void max_flow(Network &G, int s, int t) {
  while (true) {
    vector<bool> seen(G.size(), false);
    if (dfs(G, seen, s, t, INF) == 0)
      return;
  }
}

void from_s(const Network &G, vector<bool> &S, int v) {
  S[v] = true;
  for (auto &e : G[v]) {
    if (!S[e.to] && e.cap > 0)
      from_s(G, S, e.to);
  }
}

void to_t(const Network &G, vector<bool> &T, int v) {
  T[v] = true;
  for (auto &e : G[v]) {
    if (!T[e.to] && G[e.to][e.rev].cap > 0)
      to_t(G, T, e.to);
  }
}

int main() {
  int N, M, s, t;
  cin >> N >> M >> s >> t;

  vector<int> U(M), V(M);
  Network G(N);
  for (int i = 0; i < M; ++i) {
    ll c;
    cin >> U[i] >> V[i] >> c;
    add_edge(G, U[i], V[i], c);
  }

  if (s == t) {
    cout << 0 << endl;
    return 0;
  }

  max_flow(G, s, t);

  vector<bool> S(N, false), T(N, false);
  from_s(G, S, s);
  to_t(G, T, t);

  int count = 0;
  for (int i = 0; i < M; ++i) {
    if (S[V[i]] && T[U[i]])
      ++count;
  }

  cout << count << endl;
  return 0;
}
