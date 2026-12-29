#include <iostream>
#include <queue>
#include <vector>
using namespace std;
using Graph = vector<vector<int>>;

vector<bool> bfs(const Graph &G, int s) {
  vector<bool> seen(G.size(), false);
  queue<int> que;

  seen[s] = true;
  que.push(s);

  while (!que.empty()) {
    int v = que.front();
    que.pop();

    for (auto next_v : G[v]) {
      if (seen[next_v])
        continue;

      seen[next_v] = true;
      que.push(next_v);
    }
  }

  return seen;
}

int main() {
  int N, M, s, t;
  cin >> N >> M >> s >> t;

  Graph G(N);
  for (int i = 0; i < M; ++i) {
    int a, b;
    cin >> a >> b;
    G[a].push_back(b);
  }

  vector<bool> seen = bfs(G, s);

  if (seen[t])
    cout << "Yes" << endl;
  else
    cout << "No" << endl;
  return 0;
}
