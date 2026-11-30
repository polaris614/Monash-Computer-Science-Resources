#include <iostream>
#include <cstdlib>
#include <ctime>
#include <climits>

using namespace std;

/// This function simulates giving us the number of available servers.
/// Ignore its implementation, all you need to know is that when you call
/// this function it returns an integer greater than 1. And you may assume it
/// does so in O(1) time.
/// No other assumptions can be made about this function.
int available_servers()
{
    return 2 + rand() % 100;
}

/// `sublists` is the arrays that need to be merged
/// `sublist_sizes` is the size of each of those arrays (i.e. sublists[i] will have sublist_sizes[i] items)
/// `number_of_sublists` is the number of sublists passed to the function in the previous 2 parameters
int *merge_sorted_lists(int **sublists, int *sublist_sizes, int number_of_sublists)
{
    // Total number of items across every sublist
    int total = 0;
    for (int i = 0; i < number_of_sublists; i++)
    {
        total += sublist_sizes[i];
    }

    int *result = new int[total];

    // next_index[i] tracks how far we have put into sublists[i]
    int *next_index = new int[number_of_sublists];
    for (int i = 0; i < number_of_sublists; i++)
    {
        next_index[i] = 0;
    }

    // Repeatedly pick the smallest front element among all sublists that still have items left and append it to the result
    for (int pos = 0; pos < total; pos++)
    {
        int best_list = -1;
        int best_value = 0;

        for (int i = 0; i < number_of_sublists; i++)
        {
            if (next_index[i] < sublist_sizes[i])
            {
                int candidate = sublists[i][next_index[i]];
                if (best_list == -1 || candidate < best_value)
                {
                    best_value = candidate;
                    best_list = i;
                }
            }
        }

        result[pos] = best_value;
        next_index[best_list]++;
    }

    delete[] next_index;
    return result;
}

int *merge_sort(int *items, int n)
{
    // Base case: if there is 0 or 1 element in the array, it is already sorted, immediately return a pointer to the new sorted array
    if (n <= 1)
    {
        int *result = new int[n];
        for (int i = 0; i < n; i++)
        {
            result[i] = items[i];
        }
        return result;
    }

    // Ask for the next k (the number of servers currently available)
    // To ensure k <= n always:
    int k = available_servers();
    if (k > n)
    {
        k = n;
    }

    // Work out how many items go in each of the k groups as evenly as possible
    // With base = n / k and rem = n % k, giving the first rem groups one extra item makes every group size either base or base + 1
    // so no two groups differ by more than 1 item
    int *sizes = new int[k];
    int base = n / k;
    int rem = n % k;
    for (int i = 0; i < k; i++)
    {
        if (i < rem)
        {
            sizes[i] = base + 1;
        }
        else
        {
            sizes[i] = base;
        }
    }

    // Copy the relevant items into each of the k sublists
    int **sublists = new int *[k];
    int offset = 0;
    for (int i = 0; i < k; i++)
    {
        sublists[i] = new int[sizes[i]];
        for (int j = 0; j < sizes[i]; j++)
        {
            sublists[i][j] = items[offset + j];
        }
        offset += sizes[i];
    }

    // Sort each sublist recursively
    int **sorted_sublists = new int *[k];
    for (int i = 0; i < k; i++)
    {
        sorted_sublists[i] = merge_sort(sublists[i], sizes[i]);
        delete[] sublists[i];
    }
    delete[] sublists;

    // Merge the k sorted sublists back into one sorted array
    int *merged = merge_sorted_lists(sorted_sublists, sizes, k);

    for (int i = 0; i < k; i++)
    {
        delete[] sorted_sublists[i];
    }
    delete[] sorted_sublists;
    delete[] sizes;

    return merged;
}

int main(int argc, char **argv)
{

    bool data_from_console = argc == 1; // run './a.out' and './a.out bottom text' to see the difference

    int *sorted;
    int n;

    if (data_from_console)
    {

        srand(10001);

        cout << "Enter number of data values:" << endl;
        cin >> n;
        int *data = new int[n];
        cout << "Enter data values:" << endl;
        for (int i = 0; i < n; i++)
        {
            cin >> data[i];
        }
        sorted = merge_sort(data, n);
        delete[] data;
    }
    else
    {
        srand(time(nullptr));
        n = 10;
        int data[] = {9, 4, 7, 2, 1, 6, 8, 3, 5, 0};

        sorted = merge_sort(data, n);
    }

    cout << "Sorted values:" << endl;
    for (int i = 0; i < n; i++)
    {
        cout << sorted[i] << " ";
        if ((i & 31) == 31)
            cout << '\n'; // Break up lines so that line by line diff is useful
    }
    cout << endl;

    delete[] sorted;

    return 0;
}
