#include <iostream>
#include <vector>
using namespace std;
using ll = long long;

const ll NEG_INF = -(1LL << 60);

struct Edge {
  int from, to;
  ll w;
};

int main() {
  int N, M;
  cin >> N >> M;

  vector<Edge> edges(M);
  for (auto &e : edges)
    cin >> e.from >> e.to >> e.w;

  vector<ll> dist(N, NEG_INF);
  dist[0] = 0;

  for (int iter = 0; iter < N - 1; ++iter) {
    for (const auto &e : edges) {
      if (dist[e.from] == NEG_INF)
        continue;

      dist[e.to] = max(dist[e.to], dist[e.from] + e.w);
    }
  }

  vector<bool> unbounded(N, false);

  for (int iter = 0; iter < N; ++iter) {
    for (const auto &e : edges) {
      if (dist[e.from] == NEG_INF)
        continue;

      if (unbounded[e.from] || dist[e.from] + e.w > dist[e.to])
        unbounded[e.to] = true;
    }
  }

  if (unbounded[N - 1])
    cout << "inf" << endl;
  else
    cout << dist[N - 1] << endl;
  return 0;
}
