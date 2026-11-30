#include <iostream>

using namespace std;

template <typename T>
class MonotonicStack
{
public:
    MonotonicStack(int capacity)
    {
        items = new T[capacity];
        count = 0;
    }

    ~MonotonicStack() { delete[] items; }

    // The stack owns a raw array so copying it would lead to a double delete
    // We dont allow copy constructor here and lead them to deletion
    // By default, the copy constructor will be run normally, but we are overriding the copy constructor so it lead to deletion
    MonotonicStack(const MonotonicStack &) = delete;
    MonotonicStack &operator=(const MonotonicStack &) = delete;

    void push(const T &value)
    {
        popAtMost(value);
        items[count++] = value;
    }

    void popAtMost(const T &value)
    {
        while (count > 0 && items[count - 1] <= value)
        {
            count--;
        }
    }

    const T &top() const { return items[count - 1]; }
    bool empty() const { return count == 0; }

private:
    T *items; // items[0] is the bottom, items[count - 1] is the top
    int count;
};

struct Gate
{
    int index;
    int clearance;
};

bool operator<=(const Gate &a, const Gate &b) { return a.clearance <= b.clearance; }

int *solve(int n, int gates[], int keycards[])
{
    // Solve the reachability problem described in the spec.
    // n is the number of gates/keycards.
    // gates is the clearance level of each gate, read from top to bottom
    // keycards is the clearance level of each keycard, read from top to bottom
    // You should return an n length array where the ith index tells us how many gates could be opened from the ith room (top to bottom).

    // In the example in the spec, the input would be:
    // n: 8
    // gates: [5, 2, 3, 2, 2, 3, 1, 2]
    // keycards: [1, 4, 1, 1, 3, 2, 0, 2]
    // And your function should return:
    // [0, 1, 0, 0, 4, 0, 0, 2]

    // Gate i is the gate directly above room i. We walk down the corridor from
    //  the top room to the bottom room. After room i has been processed,
    //  the stack holds the gates at or above gate i that could still stop someone
    //  who starts in room i or lower, with the nearest such gate on top.
    int *result = new int[n];
    MonotonicStack<Gate> blockers(n);

    for (int i = 0; i < n; i++)
    {
        // Gate i becomes a candidate blocker. Anyone who reaches a gate above gate i has already opened gate i, so they hold a card with clearance >= gates[i].
        // Any gate above with clearance <= gates[i] can never stop them and push() pops exactly those gates
        blockers.push(Gate{i, gates[i]});

        // 2. Anyone who faces gate i, or a gate above it, is in room i or has walked through it, so they carry keycard i. Every gate that this card opens can never stop them either
        blockers.popAtMost(Gate{i, keycards[i]});

        // 3. The nearest gate left is where someone starting in room i gets stucked. If no gate is left, they open all i+1 gates to the top
        if (blockers.empty())
        {
            result[i] = i + 1;
        }
        else
        {
            result[i] = i - blockers.top().index;
        }
    }
    return result;
}

int ontrack_test()
{
    int n;
    int *gates;
    int *keycards;
    cout << "Enter n: " << endl;
    cin >> n;
    gates = new int[n];
    keycards = new int[n];
    cout << "Enter gates: " << endl;
    for (int i = 0; i < n; i++)
    {
        cin >> gates[i];
    }
    cout << "Enter keycards: " << endl;
    for (int i = 0; i < n; i++)
    {
        cin >> keycards[i];
    }
    if (!cin)
    {
        cout << "ERROR: could not read input data" << endl;
        delete[] gates;
        delete[] keycards;
        return 1;
    }

    int *result = solve(n, gates, keycards);
    for (int i = 0; i < n; i++)
    {
        cout << result[i] << " ";
    }
    cout << endl;
    delete[] gates;
    delete[] keycards;
    delete[] result;
    return 0;
}

int main(int argc, char **argv)
{
    if (argc != 1)
    {
        return ontrack_test();
    }
    int n = 8;
    int *gates = new int[]{5, 2, 3, 2, 2, 3, 1, 2};
    int *keycards = new int[]{1, 4, 1, 1, 3, 2, 0, 2};
    int *result = solve(n, gates, keycards);
    for (int i = 0; i < n; i++)
    {
        cout << result[i] << " ";
    }
    cout << endl;
    delete[] gates;
    delete[] keycards;
    delete[] result;
    return 0;
}