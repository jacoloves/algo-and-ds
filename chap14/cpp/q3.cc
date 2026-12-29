#include <iostream>
#include <queue>
#include <vector>
using namespace std;
using Graph = vector<vector<int>>;

int main() {
  int N, M;
  cin >> N >> M;

  Graph G(N);
  for (int i = 0; i < M; ++i) {
    int a, b;
    cin >> a >> b;
    G[a - 1].push_back(b - 1);
  }

  int s, t;
  cin >> s >> t;
  --s;
  --t;

  vector<vector<int>> dist(N, vector<int>(3, -1));
  queue<pair<int, int>> que;

  dist[s][0] = 0;
  que.push({s, 0});

  while (!que.empty()) {
    auto [v, r] = que.front();
    que.pop();

    int nr = (r + 1) % 3;

    for (auto next_v : G[v]) {
      if (dist[next_v][nr] != -1)
        continue;

      dist[next_v][nr] = dist[v][r] + 1;
      que.push({next_v, nr});
    }
  }

  cout << dist[t][0] << endl;
  return 0;
}
