#include <iostream>
#include <string>

using namespace std;

struct Post
{
    string username;
    string type; // will be either "photo" or "video"
    int likes;
    int comments;
    int length_in_seconds; // only applies if it's a video
    int posted_timestamp;  // the timestamp of when it was posted
};

bool comesBefore(Post a, Post b)
{
    if (a.likes != b.likes)
    {
        return a.likes > b.likes;
    }

    return a.posted_timestamp < b.posted_timestamp; // Older timestamp get the order first
}

int bubbleSort(Post posts[], int n, int mem_write_cost, int mem_read_cost)
{
    int cost = 0;

    for (int i = 0; i < n - 1; i++)
    {
        bool swapped = false;

        for (int j = 0; j < n - i - 1; j++)
        {
            cost += 2 * mem_read_cost; // Reading posts[j] and posts[j+1] (two elements)

            if (!comesBefore(posts[j], posts[j + 1]))
            {
                Post temp = posts[j]; // read

                cost += 2 * mem_read_cost;
                cost += 2 * mem_write_cost;

                posts[j] = posts[j + 1]; // read + write
                posts[j + 1] = temp;     // write

                swapped = true;
            }
        }
        if (!swapped)
        {
            break;
        }
    }
    return cost;
}

// Selection sorting is good when writes are expensive because it performs very few swaps
int selectionSort(Post posts[], int n, int mem_write_cost, int mem_read_cost)
{
    int cost = 0;

    for (int i = 0; i < n - 1; i++)
    {
        int best = i;

        for (int j = i + 1; j < n; j++)
        {
            cost += 2 * mem_read_cost;

            if (comesBefore(posts[j], posts[best]))
            {
                best = j;
            }
        }

        if (best != i)
        {
            Post temp = posts[i];

            cost += 2 * mem_read_cost;
            cost += 2 * mem_write_cost;

            posts[i] = posts[best];
            posts[best] = temp;
        }
    }

    return cost;
}

int insertionSort(Post posts[], int n, int mem_write_cost, int mem_read_cost)
{
    int cost = 0;

    for (int i = 1; i < n; i++)
    {
        Post key = posts[i];

        // Read key
        cost += mem_read_cost;

        int j = i - 1;

        while (j >= 0)
        {
            cost += 2 * mem_read_cost;

            if (comesBefore(posts[j], key))
            {
                break;
            }

            posts[j + 1] = posts[j];

            cost += mem_read_cost;
            cost += mem_write_cost;

            j--;
        }

        posts[j + 1] = key;

        cost += mem_write_cost;
    }

    return cost;
}

// Checks whether the array is already sorted
bool isSorted(Post posts[], int n, int mem_read_cost, int &costOut)
{
    costOut = 0;

    for (int i = 0; i < n - 1; i++)
    {
        costOut += 2 * mem_read_cost;

        if (!comesBefore(posts[i], posts[i + 1]))
        {
            return false;
        }
    }

    return true;
}

int sort_posts(Post posts[], int n, int mem_write_cost, int mem_read_cost, int mem_store_cost)
{
    if (n <= 1)
    {
        return 0;
    }

    int checkCost = 0;
    bool sorted = isSorted(posts, n, mem_read_cost, checkCost);

    if (sorted)
    {
        // Already sorted: bubble sort's early termination makes this the cheapest option
        return checkCost + bubbleSort(posts, n, mem_write_cost, mem_read_cost);
    }

    // Not sorted: choose between selection and insertion sort based on which operation is more expensive on this hardware
    if (mem_write_cost > mem_read_cost)
    {
        return checkCost + selectionSort(posts, n, mem_write_cost, mem_read_cost);
    }

    return checkCost + insertionSort(posts, n, mem_write_cost, mem_read_cost);
}

void printLikes(Post posts[], int n)
{
    for (int i = 0; i < n; i++)
    {
        cout << posts[i].likes;
        if (i != n - 1)
        {
            cout << ", ";
        }
    }
    cout << endl;
}

void printPosts(Post posts[], int n)
{
    for (int i = 0; i < n; i++)
    {
        cout << "(likes=" << posts[i].likes << ", ts=" << posts[i].posted_timestamp << ")";
        if (i != n - 1)
        {
            cout << ", ";
        }
    }
    cout << endl;
}

void runTest(string label, Post posts[], int n, int mem_write_cost, int mem_read_cost, int mem_store_cost, bool showTimestamps = false)
{
    cout << label << endl;
    cout << "Before: ";
    if (showTimestamps)
        printPosts(posts, n);
    else
        printLikes(posts, n);

    int cost = sort_posts(posts, n, mem_write_cost, mem_read_cost, mem_store_cost);

    cout << "After:  ";
    if (showTimestamps)
    {
        printPosts(posts, n);
    }
    else
    {
        printLikes(posts, n);
    }
    cout << "Cost: " << cost << endl;
    cout << endl;
}

int main()
{
    // Test 1:the original scaffold case (ascending input)
    {
        Post posts[10];
        for (int i = 0; i < 10; i++)
        {
            posts[i].username = "Cool user";
            posts[i].type = "photo";
            posts[i].likes = i;
            posts[i].comments = 3 * i;
            posts[i].length_in_seconds = 0;
            posts[i].posted_timestamp = i;
        }
        runTest("Scaffold case: ascending likes", posts, 10, 1, 1, 1);
    }

    // Test 2:already sorted correctly (should trigger the bubble sort)
    {
        Post posts[10];
        for (int i = 0; i < 10; i++)
        {
            posts[i].username = "Cool user";
            posts[i].type = "photo";
            posts[i].likes = 10 - i;
            posts[i].comments = 0;
            posts[i].length_in_seconds = 0;
            posts[i].posted_timestamp = i;
        }
        runTest("Already sorted (descending likes)", posts, 10, 1, 1, 1);
    }

    // Test 3:reverse order (worst case for comparisons)
    {
        Post posts[10];
        for (int i = 0; i < 10; i++)
        {
            posts[i].username = "Cool user";
            posts[i].type = "photo";
            posts[i].likes = i;
            posts[i].comments = 0;
            posts[i].length_in_seconds = 0;
            posts[i].posted_timestamp = i;
        }
        runTest("Reverse order, write-expensive costs", posts, 10, 20, 2, 1);
    }

    // Test 4:random order
    {
        Post posts[12];
        int randomLikes[12] = {4, 17, 2, 9, 25, 1, 8, 14, 6, 3, 20, 11};
        for (int i = 0; i < 12; i++)
        {
            posts[i].username = "Cool user";
            posts[i].type = "photo";
            posts[i].likes = randomLikes[i];
            posts[i].comments = 0;
            posts[i].length_in_seconds = 0;
            posts[i].posted_timestamp = i;
        }
        runTest("Random order, read-expensive costs", posts, 12, 2, 20, 1);
    }

    // Test 5:tie-heavy input, must follow timestamp order
    {
        Post posts[8];
        int likes[8] = {5, 5, 5, 5, 5, 5, 5, 5};
        int timestamps[8] = {70, 10, 40, 20, 60, 30, 50, 80};
        for (int i = 0; i < 8; i++)
        {
            posts[i].username = "Cool user";
            posts[i].type = "photo";
            posts[i].likes = likes[i];
            posts[i].comments = 0;
            posts[i].length_in_seconds = 0;
            posts[i].posted_timestamp = timestamps[i];
        }
        runTest("All-tied likes, sort by timestamp only", posts, 8, 5, 5, 1, true); // Activate the showtimestamp function
    }

    // Test 6:same random input as Test 4, but writing is more expensive this time to show the algorithm choice actually changes with the cost ratio
    {
        Post posts[12];
        int randomLikes[12] = {4, 17, 2, 9, 25, 1, 8, 14, 6, 3, 20, 11};
        for (int i = 0; i < 12; i++)
        {
            posts[i].username = "Cool user";
            posts[i].type = "photo";
            posts[i].likes = randomLikes[i];
            posts[i].comments = 0;
            posts[i].length_in_seconds = 0;
            posts[i].posted_timestamp = i;
        }
        runTest("Same random order as Test 4, write-expensive costs", posts, 12, 20, 2, 1);
    }

    return 0;
}