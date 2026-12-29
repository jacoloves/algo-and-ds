#include <iostream>
#include <vector>
using namespace std;
using ll = long long;
using Graph = vector<vector<int>>;

const ll MOD = 1000000007;

int main() {
  int N;
  cin >> N;

  Graph G(N);
  for (int i = 0; i < N - 1; ++i) {
    int a, b;
    cin >> a >> b;
    --a, --b;
    G[a].push_back(b);
    G[b].push_back(a);
  }

  vector<int> order = {0};
  vector<int> parent(N, -1);
  for (int i = 0; i < (int)order.size(); ++i) {
    int v = order[i];
    for (auto ch : G[v]) {
      if (ch == parent[v])
        continue;
      parent[ch] = v;
      order.push_back(ch);
    }
  }

  vector<ll> not_take(N, 1), take(N, 1);

  for (int i = N - 1; i > 0; --i) {
    int v = order[i];
    int p = parent[v];

    not_take[p] = not_take[p] * ((not_take[v] + take[v]) % MOD) % MOD;
    take[p] = take[p] * not_take[v] % MOD;
  }

  cout << (not_take[0] + take[0]) % MOD << endl;
  return 0;
}
