#include <iostream>
#include <string>
#include <vector>
#include <random>
#include <chrono>
#include <cstdlib>

using namespace std;

// ---------------- Original implementation (unmodified logic) ----------------

void bubble_sort(string items[], int n)
{
    for (int i = 0; i < n; i++)
    {
        for (int j = 0; j < n - i - 1; j++)
        {
            if (items[j] > items[j + 1])
            {
                string temp = items[j];
                items[j] = items[j + 1];
                items[j + 1] = temp;
            }
        }
    }
}

bool binary_search(string items[], int n, string target)
{
    int low = 0;
    int high = n - 1;

    while (low <= high)
    {
        int mid = (low + high) / 2;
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

bool linear_search(string items[], int n, string target)
{
    for (int i = 0; i < n; i++)
    {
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

    if (liked)
    {
        score += 1;
    }
    if (commented)
    {
        score += 3;
    }
    if (shared)
    {
        score += 5;
    }

    if (liked && commented && shared)
    {
        score += 12;
    }
    else if (commented && shared)
    {
        score += 8;
    }
    else if (liked && shared)
    {
        score += 6;
    }
    else if (liked && commented)
    {
        score += 4;
    }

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

// ---------------- Benchmark harness ----------------

// Generates n pseudo-random usernames of the form "user<random 7-digit number>"
vector<string> gen_users(int n, mt19937 &rng)
{
    uniform_int_distribution<int> dist(0, 9999999);
    vector<string> v;
    v.reserve(n);
    for (int i = 0; i < n; i++)
    {
        v.push_back("user" + to_string(dist(rng)));
    }
    return v;
}

int main(int argc, char *argv[])
{
    if (argc != 4)
    {
        cerr << "Usage: " << argv[0] << " <num_likes> <num_comments> <num_shares>" << endl;
        return 1;
    }

    int l = atoi(argv[1]);
    int c = atoi(argv[2]);
    int s = atoi(argv[3]);

    mt19937 rng(42); // fixed seed for reproducibility

    vector<string> likes_v = gen_users(l, rng);
    vector<string> comments_v = gen_users(c, rng);
    vector<string> shares_v = gen_users(s, rng);

    // Copy into raw arrays as the original function signature expects (string[])
    string *likes = new string[l];
    string *comments = new string[c];
    string *shares = new string[s];
    for (int i = 0; i < l; i++)
        likes[i] = likes_v[i];
    for (int i = 0; i < c; i++)
        comments[i] = comments_v[i];
    for (int i = 0; i < s; i++)
        shares[i] = shares_v[i];

    auto start = chrono::high_resolution_clock::now();
    int score = engagement_score(likes, l, comments, c, shares, s);
    auto end = chrono::high_resolution_clock::now();

    double ms = chrono::duration<double, milli>(end - start).count();

    cout << "l=" << l << " c=" << c << " s=" << s
         << " score=" << score
         << " time_ms=" << ms << endl;

    delete[] likes;
    delete[] comments;
    delete[] shares;
    return 0;
}