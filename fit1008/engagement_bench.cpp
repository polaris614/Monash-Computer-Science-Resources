#include <iostream>
#include <string>
#include <vector>
#include <chrono>
#include <random>
#include <unordered_set>
#include <iomanip>

using namespace std;

// Global operation counter used purely to empirically validate the
// analytical operation counts derived in the report. It is incremented
// at every elementary comparison the algorithm performs - it does not
// change the algorithm's behaviour or output in any way.
long long g_ops = 0;

// ---- Original logic, unmodified, with counter increments added ----

void bubble_sort(string items[], int n)
{
    for (int i = 0; i < n; i++)
    {
        for (int j = 0; j < n - i - 1; j++)
        {
            g_ops++; // items[j] > items[j+1] comparison
            if (items[j] > items[j + 1])
            {
                string temp = items[j];
                items[j] = items[j + 1];
                items[j + 1] = temp;
            }
        }
    }
}

bool binary_search(string items[], int n, const string &target)
{
    int low = 0;
    int high = n - 1;

    while (low <= high)
    {
        int mid = (low + high) / 2;
        g_ops++; // items[mid] == target comparison (represents the O(1) work per iteration)
        if (items[mid] == target)
        {
            return true;
        }
        else if (items[mid] < target)
        {
            low = mid + 1;
        }
        else
        {
            high = mid - 1;
        }
    }

    return false;
}

bool linear_search(string items[], int n, const string &target)
{
    for (int i = 0; i < n; i++)
    {
        g_ops++; // items[i] == target comparison
        if (items[i] == target)
        {
            return true;
        }
    }

    return false;
}

int user_score(bool liked, bool commented, bool shared)
{
    int score = 0;
    g_ops += 7; // fixed number of comparisons regardless of input (O(1))

    if (liked)
        score += 1;
    if (commented)
        score += 3;
    if (shared)
        score += 5;

    if (liked && commented && shared)
        score += 12;
    else if (commented && shared)
        score += 8;
    else if (liked && shared)
        score += 6;
    else if (liked && commented)
        score += 4;

    return score;
}

int count_liked(string sorted_likes[], int l, string comments[], int c, string shares[], int s)
{
    int score = 0;
    for (int i = 0; i < l; i++)
    {
        string user = sorted_likes[i];
        bool liked = true;
        bool commented = linear_search(comments, c, user);
        bool shared = linear_search(shares, s, user);
        score += user_score(liked, commented, shared);
    }
    return score;
}

int count_comment_no_like(string sorted_likes[], int l, string comments[], int c, string shares[], int s)
{
    int score = 0;
    for (int i = 0; i < c; i++)
    {
        string user = comments[i];
        bool liked = binary_search(sorted_likes, l, user);
        if (!liked)
        {
            bool commented = true;
            bool shared = linear_search(shares, s, user);
            score += user_score(liked, commented, shared);
        }
    }
    return score;
}

int count_only_share(string sorted_likes[], int l, string comments[], int c, string shares[], int s)
{
    int score = 0;
    for (int i = 0; i < s; i++)
    {
        string user = shares[i];
        bool liked = binary_search(sorted_likes, l, user);
        bool commented = linear_search(comments, c, user);
        if (!liked && !commented)
        {
            bool shared = true;
            score += user_score(liked, commented, shared);
        }
    }
    return score;
}

int engagement_score(string likes[], int l, string comments[], int c, string shares[], int s)
{
    bubble_sort(likes, l);

    int score = 0;
    score += count_liked(likes, l, comments, c, shares, s);
    score += count_comment_no_like(likes, l, comments, c, shares, s);
    score += count_only_share(likes, l, comments, c, shares, s);

    return score;
}

// ---- Benchmark harness ----

vector<string> make_usernames(int n, unsigned seed)
{
    // Generates n distinct pseudo-random username strings, worst case for
    // linear_search / binary_search (mostly not found -> full scans).
    mt19937 rng(seed);
    unordered_set<string> seen;
    vector<string> out;
    out.reserve(n);
    while ((int)out.size() < n)
    {
        unsigned long long v = rng();
        string name = "user" + to_string(v);
        if (seen.insert(name).second)
        {
            out.push_back(name);
        }
    }
    return out;
}

int main()
{
    // Equal-sized likes/comments/shares arrays, worst case (near-zero overlap)
    // so every linear_search / binary_search scans to completion.
    vector<int> sizes = {500, 1000, 2000, 4000, 8000, 16000};

    cout << left << setw(10) << "n"
         << setw(16) << "ops(counted)"
         << setw(16) << "time_ms" << endl;

    for (int n : sizes)
    {
        vector<string> likes_v = make_usernames(n, 1);
        vector<string> comments_v = make_usernames(n, 2);
        vector<string> shares_v = make_usernames(n, 3);

        // Copy into raw arrays because engagement_score sorts likes in place.
        string *likes = new string[n];
        string *comments = new string[n];
        string *shares = new string[n];
        for (int i = 0; i < n; i++)
        {
            likes[i] = likes_v[i];
            comments[i] = comments_v[i];
            shares[i] = shares_v[i];
        }

        g_ops = 0;
        auto start = chrono::high_resolution_clock::now();
        int score = engagement_score(likes, n, comments, n, shares, n);
        auto end = chrono::high_resolution_clock::now();
        double ms = chrono::duration<double, milli>(end - start).count();

        cout << left << setw(10) << n
             << setw(16) << g_ops
             << setw(16) << fixed << setprecision(3) << ms
             << " (score=" << score << ")" << endl;

        delete[] likes;
        delete[] comments;
        delete[] shares;
    }

    return 0;
}
