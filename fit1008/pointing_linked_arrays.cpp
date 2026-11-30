#include <iostream>
#include <string>

using namespace std;

const int NODE_CAPACITY = 100; // each node array holds up to 100 items

struct Node
{
    int values[NODE_CAPACITY]; // fixed-size array holding up to 100 items
    int count = 0;             // count number of slots in array are current stored
    Node *next = nullptr;      // pointer to the next node in the chain
};

struct PointingLinkedArrays
{
    Node *head = nullptr; // first node in the chain
    Node *tail = nullptr; // last node in the chain so that appending is quick
    int size = 0;         // total number of items across all nodes

    int get_size()
    {
        return size;
    }

    // Time complexity: O(1)
    // Always append into the tail node's array (O(1) array write) and only
    // allocate a new node and relink the tail pointer every 100 times
    // which is also O(1). We don't have to traverse the list to append because we keep a pointer directly to the tail node.
    void append(int value)
    {
        // Creating the first item in the array
        if (head == nullptr)
        {
            head = new Node();
            tail = head;
        }

        if (tail->count == NODE_CAPACITY)
        {
            // Current tail node's array is full so allocate a new node
            // and make it the new tail.
            Node *new_node = new Node();
            tail->next = new_node;
            tail = new_node;
        }

        tail->values[tail->count] = value;
        tail->count++;
        size++;
    }

    // Time complexity: O(n)
    // We first jump directly to the correct node by dividing the index by the node capacity (index / 100 tells us how many nodes to skip)
    // Then we do a direct O(1) array access within that node using index % 100.
    // So instead of iterating through n nodes one by one, we only iterate through n/100 nodes.
    // This simplifies to O(n) (Big-O drops constant factors)
    int get_index(int index)
    {
        int node_number = index / NODE_CAPACITY; // to find which node the index falls into (index 251/100 = 2, its in second Node)
        int offset = index % NODE_CAPACITY;      // to find the POSITION within the node's array (index 251%100 = 51, values[51])

        Node *current = head;
        for (int i = 0; i < node_number; i++)
        {
            current = current->next;
        }

        return current->values[offset];
    }

    void set_index(int index, int new_value)
    {
        int node_number = index / NODE_CAPACITY;
        int offset = index % NODE_CAPACITY;

        Node *current = head;
        for (int i = 0; i < node_number; i++)
        {
            current = current->next;
        }

        current->values[offset] = new_value;
    }
};

int main()
{
    PointingLinkedArrays list;
    string menu = "1. Append a new item\n2. Get value of an index\n3. Set value of an index\n4. See the current size\n5. See the menu again\n6. Quit";
    int command = 5;

    while (command != 6)
    {
        if (command == 1)
        {
            cout << "Enter the value to append:" << endl;
            int new_val;
            cin >> new_val;
            list.append(new_val);
        }
        else if (command == 2)
        {
            cout << "Enter the index:" << endl;
            int index;
            cin >> index;
            cout << "Value at index " << index << ": " << list.get_index(index) << endl;
        }
        else if (command == 3)
        {
            cout << "Enter the index:" << endl;
            int index;
            cin >> index;
            cout << "Enter the new value:" << endl;
            int new_value;
            cin >> new_value;
            list.set_index(index, new_value);
        }
        else if (command == 4)
        {
            cout << "Current size: " << list.get_size() << endl;
        }
        else if (command == 5)
        {
            cout << menu << endl;
        }

        cout << "Enter command (1-6):" << endl;
        cin >> command;
    }

    return 0;
}
