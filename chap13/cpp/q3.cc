#include <iostream>
#include <queue>
#include <vector>
using namespace std;
using Graph = vector<vector<int>>;

bool bfs(const Graph &G, int s, vector<int> &color) {
  queue<int> que;

  color[s] = 0;
  que.push(s);

  while (!que.empty()) {
    int v = que.front();
    que.pop();

    for (auto next_v : G[v]) {
      if (color[next_v] == -1) {
        color[next_v] = 1 - color[v];
        que.push(next_v);
      } else if (color[next_v] == color[v]) {
        return false;
      }
    }
  }

  return true;
}

int main() {
  int N, M;
  cin >> N >> M;

  Graph G(N);
  for (int i = 0; i < M; ++i) {
    int a, b;
    cin >> a >> b;
    G[a].push_back(b);
    G[b].push_back(a);
  }

  vector<int> color(N, -1);
  bool is_bipartite = true;

  for (int v = 0; v < N; ++v) {
    if (color[v] != -1)
      continue;

    if (!bfs(G, v, color)) {
      is_bipartite = false;
      break;
    }
  }

  cout << (is_bipartite ? "Yes" : "No") << endl;
  return 0;
}
