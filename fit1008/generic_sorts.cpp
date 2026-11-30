#include <iostream>
#include <cstdlib>
#include <ctime>

using namespace std;

struct Rectangle
{
    int width;
    int height;

    // Operator overloading: implemented within struct -> a member function of Rectangle -> a < b == a.operator<(b)
    // First const: read-only access to the "right" rectangle, Second const: do not modify "this" rectangle
    bool operator<(const Rectangle &right) const
    {
        if ((width * height) < (right.height * right.width))
        {
            return true;
        }
        else
        {
            return false;
        }
    }

    bool operator>(const Rectangle &right) const
    {
        if ((width * height) > (right.height * right.width))
        {
            return true;
        }
        else
        {
            return false;
        }
    }
};

template <typename T>
void insertion_sort(T arr[], int n)
{
    for (int i = 1; i < n; i++)
    {
        T key = arr[i];
        int j = i - 1;

        while (j >= 0 && arr[j] > key)
        {
            arr[j + 1] = arr[j];
            j--;
        }
        arr[j + 1] = key;
    }
}

template <typename T>
void merge(T arr[], int left, int mid, int right)
{
    int n1 = mid - left + 1;
    int n2 = right - mid;

    T *left_arr = new T[n1];
    T *right_arr = new T[n2];

    for (int i = 0; i < n1; i++)
        left_arr[i] = arr[left + i];
    for (int j = 0; j < n2; j++)
        right_arr[j] = arr[mid + 1 + j];

    int i = 0, j = 0, k = left;

    while (i < n1 && j < n2)
    {
        if (left_arr[i] < right_arr[j])
        {
            arr[k] = left_arr[i];
            i++;
        }
        else
        {
            arr[k] = right_arr[j];
            j++;
        }
        k++;
    }

    while (i < n1)
    {
        arr[k] = left_arr[i];
        i++;
        k++;
    }
    while (j < n2)
    {
        arr[k] = right_arr[j];
        j++;
        k++;
    }

    delete[] left_arr;
    delete[] right_arr;
}

template <typename T>
void merge_sort(T arr[], int left, int right)
{
    if (left >= right)
        return;
    int mid = left + (right - left) / 2;
    merge_sort(arr, left, mid);
    merge_sort(arr, mid + 1, right);
    merge(arr, left, mid, right);
}

// Overload so it can be called the same way as insertion_sort: merge_sort(arr, n)
template <typename T>
void merge_sort(T arr[], int n)
{
    merge_sort(arr, 0, n - 1);
}

int main()
{
    srand(time(nullptr));
    Rectangle rects_1[10], rects_2[10];

    for (int i = 0; i < 10; i++)
    {
        rects_1[i].width = rand() % 20;
        rects_1[i].height = rand() % 20;
        rects_2[i].width = rects_1[i].width;
        rects_2[i].height = rects_1[i].height;
    }

    insertion_sort(rects_1, 10);
    merge_sort(rects_2, 10);
    int last_area = -1;

    for (int i = 0; i < 10; i++)
    {
        int cur_area = rects_1[i].width * rects_1[i].height;
        if (cur_area < last_area)
        {
            cout << "The sorted arrays don't match!" << endl;
            return 1;
        }
        last_area = cur_area;
    }

    for (int i = 0; i < 10; i++)
    {
        if (rects_1[i].width != rects_2[i].width || rects_1[i].height != rects_2[i].height)
        {
            cout << "The sorted arrays don't match!" << endl;
            return 1;
        }
    }

    cout << "Everything seems fine : )" << endl;

    // Extra tests: other types

    // Test with ints
    int int_arr_1[7] = {5, 2, 9, 1, 5, 6, -3};
    int int_arr_2[7] = {5, 2, 9, 1, 5, 6, -3};
    insertion_sort(int_arr_1, 7);
    merge_sort(int_arr_2, 7);
    cout << "\nint insertion_sort result: ";
    for (int i = 0; i < 7; i++)
        cout << int_arr_1[i] << " ";
    cout << endl;
    cout << "int merge_sort result:     ";
    for (int i = 0; i < 7; i++)
        cout << int_arr_2[i] << " ";
    cout << endl;

    // Test with doubles
    double dbl_arr_1[5] = {3.3, 1.1, 2.2, -5.5, 0.0};
    double dbl_arr_2[5] = {3.3, 1.1, 2.2, -5.5, 0.0};
    insertion_sort(dbl_arr_1, 5);
    merge_sort(dbl_arr_2, 5);
    cout << "\ndouble insertion_sort result: ";
    for (int i = 0; i < 5; i++)
        cout << dbl_arr_1[i] << " ";
    cout << endl;
    cout << "double merge_sort result:     ";
    for (int i = 0; i < 5; i++)
        cout << dbl_arr_2[i] << " ";
    cout << endl;

    // Extra tests: edge cases

    // Empty array (n = 0) — should do nothing and not crash
    int empty_arr[1] = {0};
    insertion_sort(empty_arr, 0);
    merge_sort(empty_arr, 0);
    cout << "\nEmpty array edge case handled without crashing." << endl;

    // Single-element array — should stay unchanged
    int single_arr[1] = {42};
    insertion_sort(single_arr, 1);
    merge_sort(single_arr, 1);
    cout << "Single element array result: " << single_arr[0] << endl;

    return 0;
}