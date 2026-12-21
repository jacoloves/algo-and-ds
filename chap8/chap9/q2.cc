#include <iostream>
#include <stack>
#include <string>
#include <utility>
#include <vector>
using namespace std;

int main() {
  string s;
  cin >> s;

  stack<int> opens;
  vector<pair<int, int>> pairs;

  for (int i = 0; i < (int)s.size(); i++) {
    int pos = i + 1;

    if (s[i] == '(') {
      opens.push(pos);
    } else if (s[i] == ')') {
      if (opens.empty()) {
        cout << "No" << endl;
        cout << pos << " 文字目の ')' に対応する '(' がありません。" << endl;
        return 0;
      }
      pairs.push_back({opens.top(), pos});
      opens.pop();
    } else {
      cout << "No" << endl;
      cout << pos << " 文字目に括弧でない文字があります: " << s[i] << endl;
      return 0;
    }
  }

  if (!opens.empty()) {
    cout << "No" << endl;
    cout << opens.top() << " 文字目の '(' が閉じられていません。" << endl;
    return 0;
  }

  cout << "Yes" << endl;
  for (const auto &p : pairs)
    cout << p.first << " " << p.second << endl;
  return 0;
}
