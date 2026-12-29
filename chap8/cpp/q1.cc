#include <iostream>
#include <unordered_set>
#include <vector>
using namespace std;

int main() {
  int N, M;
  cin >> N >> M;
  unordered_set<long long> setA;
  for (int i = 0; i < N; i++) {
    long long a;
    cin >> a;
    setA.insert(a);
  }

  int count = 0;
  for (int j = 0; j < M; j++) {
    long long b;
    cin >> b;
    if (setA.count(b))
      count++;
  }

  cout << count << endl;
  return 0;
}
