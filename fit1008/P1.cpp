#include <iostream>
using namespace std;

int main()
{
    int n;
    cin >> n;

    double arr[n]; // Initializing the array

    for (int i = 0; i < n; i++)
    {
        cin >> arr[i];
    }

    bool sorted = true;

    // Check if the array is not sorted, if so then set bool sorted = false.
    for (int i = 1; i < n; i++)
    {
        if (arr[i] < arr[i - 1])
        {
            sorted = false;
            break;
        }
    }

    if (sorted)
    {
        cout << "YES" << endl;
    }
    else
    {
        cout << "NO" << endl;
    }

    return 0;
}