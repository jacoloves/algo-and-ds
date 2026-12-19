#include <iostream>
using namespace std;

long long K;

long long dfs(long long cur, int mask) {
  if (cur > K)
    return 0;

  long long cnt = (mask == 7) ? 1 : 0;

  cnt += dfs(cur * 10 + 7, mask | 4);
  cnt += dfs(cur * 10 + 5, mask | 2);
  cnt += dfs(cur * 10 + 3, mask | 1);

  return cnt;
}

int main() {
  cin >> K;

  cout << dfs(0, 0) << endl;
}
