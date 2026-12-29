#include <iostream>
#include <queue>
#include <vector>
using namespace std;
using Graph = vector<vector<int>>;

vector<int> topologial_sort(const Graph &G) {
  int N = G.size();

  vector<int> indeg(N, 0);
  for (int v = 0; v < N; ++v)
    for (auto next_v : G[v])
      ++indeg[next_v];

  queue<int> que;
  for (int v = 0; v < N; ++v)
    if (indeg[v] == 0)
      que.push(v);

  vector<int> order;
  while (!que.empty()) {
    int v = que.front();
    que.pop();

    order.push_back(v);

    for (auto next_v : G[v]) {
      --indeg[next_v];
      if (indeg[next_v] == 0)
        que.push(next_v);
    }
  }

  return order;
}

int main() {
  int N, M;
  cin >> N >> M;

  Graph G(N);
  for (int i = 0; i < M; ++i) {
    int a, b;
    cin >> a >> b;
    G[a].push_back(b);
  }

  vector<int> order = topologial_sort(G);

  if ((int)order.size() < N) {
    cout << "cycle" << endl;
    return 0;
  }

  for (auto v : order)
    cout << v << " -> ";
  cout << endl;
  return 0;
}
