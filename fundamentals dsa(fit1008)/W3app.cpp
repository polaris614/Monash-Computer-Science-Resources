#include <iostream>
using namespace std;

// =====================================================================
// IMPROVED LINKED LIST
// -----------------------------------------------------------------------
// Original problems we are fixing:
//   1. get_node_at_index() always walked from head -> O(n) every time
//   2. append() always walked to the end first             -> O(n)
//   3. There was NO way to delete a node at all
//
// Four features/improvements implemented below:
//   FEATURE 1: Tail pointer                -> O(1) append
//   FEATURE 2: Doubly-linked (prev pointer) -> O(1) removal once a node is
//                                              found, backward traversal
//   FEATURE 3: Delete operations            -> remove_at(index),
//                                              remove_value(item)
//   FEATURE 4: "Smart" index access (cursor)-> get_node_at_index() starts
//                                              its walk from whichever of
//                                              {head, tail, last-accessed
//                                              node} is closest, instead of
//                                              always starting from head.
// =====================================================================

struct Node
{
    int item;
    Node *next = nullptr;
    Node *prev = nullptr; // FEATURE 2: backward link
};

struct LinkedList
{
    Node *head = nullptr;
    Node *tail = nullptr; // FEATURE 1: tail pointer
    int size = 0;

    // FEATURE 4: remember the last node we visited, so the next lookup can
    // start from there if it happens to be close by.
    Node *cursor_node = nullptr;
    int cursor_index = -1;

    // ------------------------------------------------------------------
    // Destructor - good practice once we start deleting/allocating a lot.
    // ------------------------------------------------------------------
    ~LinkedList()
    {
        Node *current = head;
        while (current != nullptr)
        {
            Node *next = current->next;
            delete current;
            current = next;
        }
    }

    // ------------------------------------------------------------------
    // FEATURE 1: O(1) append using the tail pointer.
    // Before: append() had to walk the whole list every single call -> O(n)
    // After : we always know where the tail is -> O(1)
    // ------------------------------------------------------------------
    void append(int item)
    {
        Node *new_node_ptr = new Node;
        new_node_ptr->item = item;

        if (head == nullptr)
        {
            head = new_node_ptr;
            tail = new_node_ptr;
            size++;
            return;
        }

        new_node_ptr->prev = tail;
        tail->next = new_node_ptr;
        tail = new_node_ptr;
        size++;
    }

    // Bonus symmetric operation enabled by the tail pointer / prev links:
    // O(1) prepend (adding to the front).
    void prepend(int item)
    {
        Node *new_node_ptr = new Node;
        new_node_ptr->item = item;

        if (head == nullptr)
        {
            head = new_node_ptr;
            tail = new_node_ptr;
            size++;
            return;
        }

        new_node_ptr->next = head;
        head->prev = new_node_ptr;
        head = new_node_ptr;
        size++;

        // whatever we had cached is now shifted by one
        if (cursor_node != nullptr)
            cursor_index++;
    }

    // ------------------------------------------------------------------
    // FEATURE 4: smart index lookup.
    // Instead of always starting at head, we check three candidate
    // starting points - head (distance = index), tail
    // (distance = size-1-index) and the cursor left behind by the last
    // call (distance = |index - cursor_index|) - and start from whichever
    // is nearest, walking forward or backward as required.
    // This is especially useful when a program repeatedly accesses
    // indexes that are close together (e.g. scanning a small window).
    // ------------------------------------------------------------------
    Node *get_node_at_index(int index)
    {
        if (index < 0 || index >= size || head == nullptr)
        {
            return nullptr;
        }

        int dist_from_head = index;
        int dist_from_tail = (size - 1) - index;
        int dist_from_cursor = (cursor_node != nullptr)
                                   ? abs(index - cursor_index)
                                   : 999999999; // "infinite" if no cursor yet

        Node *current = nullptr;
        int current_index = 0;

        if (dist_from_cursor <= dist_from_head && dist_from_cursor <= dist_from_tail)
        {
            current = cursor_node;
            current_index = cursor_index;
        }
        else if (dist_from_head <= dist_from_tail)
        {
            current = head;
            current_index = 0;
        }
        else
        {
            current = tail;
            current_index = size - 1;
        }

        while (current_index < index)
        {
            current = current->next;
            current_index++;
        }
        while (current_index > index)
        {
            current = current->prev;
            current_index--;
        }

        // remember where we ended up for next time
        cursor_node = current;
        cursor_index = current_index;

        return current;
    }

    void set_index(int index, int item)
    {
        Node *node_at_index = get_node_at_index(index);
        if (node_at_index != nullptr)
        {
            node_at_index->item = item;
        }
    }

    // ------------------------------------------------------------------
    // FEATURE 3: deletion.
    // remove_at(index)   - delete the node sitting at a given index
    // remove_value(item) - delete the first node holding a given value
    // Both use the prev pointer (FEATURE 2) to unlink in O(1) once the
    // node has been located, without needing a separate "previous node"
    // walk like a singly linked list would require.
    // ------------------------------------------------------------------
    bool remove_at(int index)
    {
        Node *target = get_node_at_index(index);
        if (target == nullptr)
        {
            return false; // index out of range / empty list
        }
        unlink_node(target);
        return true;
    }

    bool remove_value(int item)
    {
        Node *current = head;
        int idx = 0;
        while (current != nullptr)
        {
            if (current->item == item)
            {
                unlink_node(current);
                return true;
            }
            current = current->next;
            idx++;
        }
        return false; // value not found
    }

    // Helper used by both delete operations above.
    void unlink_node(Node *target)
    {
        if (target->prev != nullptr)
        {
            target->prev->next = target->next;
        }
        else
        {
            head = target->next; // target was head
        }

        if (target->next != nullptr)
        {
            target->next->prev = target->prev;
        }
        else
        {
            tail = target->prev; // target was tail
        }

        // invalidate cursor if it pointed at the node we just removed
        if (cursor_node == target)
        {
            cursor_node = nullptr;
            cursor_index = -1;
        }

        delete target;
        size--;
    }

    void display()
    {
        Node *temp = head;
        while (temp != nullptr)
        {
            cout << temp->item << " ";
            temp = temp->next;
        }
        cout << endl;
    }

    // Enabled "for free" by FEATURE 2 (prev pointers).
    void display_reverse()
    {
        Node *temp = tail;
        while (temp != nullptr)
        {
            cout << temp->item << " ";
            temp = temp->prev;
        }
        cout << endl;
    }
};

// =====================================================================
// Tests
// =====================================================================
void print_test_header(const string &name)
{
    cout << "\n--- " << name << " ---" << endl;
}

int main()
{
    // ---------------- Original scaffold behaviour still works ----------------
    print_test_header("Original scaffold behaviour");
    LinkedList list;
    list.append(10);
    list.append(20);
    list.append(30);
    cout << "Linked List: ";
    list.display();

    list.set_index(1, 25);
    cout << "Linked List after setting index 1 to 25: ";
    list.display();

    cout << "Item at index 2: " << list.get_node_at_index(2)->item << endl;

    // ---------------- FEATURE 1: O(1) append + prepend ----------------
    print_test_header("Feature 1: append() / prepend() use tail pointer");
    LinkedList l1;
    for (int i = 1; i <= 5; i++)
        l1.append(i * 10); // 10 20 30 40 50
    l1.prepend(0);         // 0 10 20 30 40 50
    cout << "Expected: 0 10 20 30 40 50" << endl;
    cout << "Got:      ";
    l1.display();
    cout << "tail->item should be 50, got: " << l1.tail->item << endl;
    cout << "size should be 6, got: " << l1.size << endl;

    // ---------------- FEATURE 2: doubly linked / reverse traversal ----------------
    print_test_header("Feature 2: doubly linked list -> display_reverse()");
    cout << "Forward:  ";
    l1.display();
    cout << "Reverse:  ";
    l1.display_reverse();
    cout << "Expected reverse: 50 40 30 20 10 0" << endl;

    // ---------------- FEATURE 3: deletion ----------------
    print_test_header("Feature 3: remove_at() and remove_value()");
    LinkedList l2;
    for (int i = 1; i <= 5; i++)
        l2.append(i); // 1 2 3 4 5
    cout << "Before delete: ";
    l2.display();

    l2.remove_at(0); // remove head (1)
    cout << "After remove_at(0):        ";
    l2.display();
    cout << "Expected: 2 3 4 5" << endl;

    l2.remove_at(l2.size - 1); // remove tail (5)
    cout << "After remove_at(last):     ";
    l2.display();
    cout << "Expected: 2 3 4" << endl;

    l2.remove_value(3); // remove middle value
    cout << "After remove_value(3):     ";
    l2.display();
    cout << "Expected: 2 4" << endl;

    bool removed_missing = l2.remove_value(999);
    cout << "remove_value(999) [not present] returned: "
         << (removed_missing ? "true (WRONG)" : "false (correct)") << endl;

    // Edge case: delete down to empty list, then delete again
    l2.remove_at(0);
    l2.remove_at(0);
    cout << "After emptying the list, size = " << l2.size
         << ", head is " << (l2.head == nullptr ? "nullptr (correct)" : "NOT nullptr (WRONG)") << endl;
    bool removed_from_empty = l2.remove_at(0);
    cout << "remove_at(0) on empty list returned: "
         << (removed_from_empty ? "true (WRONG)" : "false (correct)") << endl;

    // Edge case: single-element list, delete the only node
    LinkedList l3;
    l3.append(42);
    l3.remove_at(0);
    cout << "Single-element list after removing its only node -> head: "
         << (l3.head == nullptr ? "nullptr (correct)" : "NOT nullptr (WRONG)")
         << ", tail: " << (l3.tail == nullptr ? "nullptr (correct)" : "NOT nullptr (WRONG)") << endl;

    // ---------------- FEATURE 4: cursor-based smart access ----------------
    print_test_header("Feature 4: cursor speeds up nearby repeated access");
    LinkedList l4;
    for (int i = 0; i < 10; i++)
        l4.append(i); // 0..9

    Node *a = l4.get_node_at_index(8); // starts from tail (closer): dist 1
    Node *b = l4.get_node_at_index(7); // now starts from cursor (index 8): dist 1
    Node *c = l4.get_node_at_index(0); // starts from head: dist 0
    cout << "get_node_at_index(8) = " << a->item << " (expected 8)" << endl;
    cout << "get_node_at_index(7) = " << b->item << " (expected 7)" << endl;
    cout << "get_node_at_index(0) = " << c->item << " (expected 0)" << endl;

    // Out-of-range access should safely return nullptr, not crash
    Node *oob = l4.get_node_at_index(100);
    cout << "get_node_at_index(100) [out of range] = "
         << (oob == nullptr ? "nullptr (correct)" : "NOT nullptr (WRONG)") << endl;
    Node *negative = l4.get_node_at_index(-1);
    cout << "get_node_at_index(-1) [out of range] = "
         << (negative == nullptr ? "nullptr (correct)" : "NOT nullptr (WRONG)") << endl;

    cout << "\nAll tests completed." << endl;
    return 0;
}
