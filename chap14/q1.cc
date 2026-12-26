#include <algorithm>
#include <iostream>
#include <queue>
#include <vector>

using namespace std;
using Graph = vector<vector<int>>;

int main() {
  int N, M;
  cin >> N >> M;

  Graph G(N);
  vector<int> indeg(N, 0);
  for (int i = 0; i < M; ++i) {
    int a, b;
    cin >> a >> b;
    --a;
    --b;
    G[a].push_back(b);
    ++indeg[b];
  }

  queue<int> que;
  for (int v = 0; v < N; ++v)
    if (indeg[v] == 0)
      que.push(v);

  vector<int> dp(N, 0);

  while (!que.empty()) {
    int v = que.front();
    que.pop();

    for (auto next_v : G[v]) {
      dp[next_v] = max(dp[next_v], dp[v] + 1);

      if (--indeg[next_v] == 0)
        que.push(next_v);
    }
  }

  cout << *max_element(dp.begin(), dp.end()) << endl;
  return 0;
}
