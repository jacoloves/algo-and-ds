#include <iostream>
#include <unordered_map>
using namespace std;

int main() {
  int N, M;
  cin >> N >> M;
  unordered_map<long long, long long> freq;
  for (int i = 0; i < N; i++) {
    long long a;
    cin >> a;
    freq[a]++;
  }

  long long total = 0;
  for (int j = 0; j < M; j++) {
    long long b;
    cin >> b;
    auto it = freq.find(b);
    if (it != freq.end())
      total += it->second;
  }

  cout << total << endl;
  return 0;
}
