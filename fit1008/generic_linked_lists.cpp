#include <iostream>
using namespace std;

template <typename T>
struct Node
{
    T item;
    Node<T> *next = nullptr;
};

template <typename T>
struct LinkedList
{
    Node<T> *first_node = nullptr;

    int size = 0;

    // TODO: determine what should the input of the method be and implement it
    void append(T item)
    {
        Node<T> *new_node = new Node<T>();
        new_node->item = item;
        new_node->next = nullptr;

        if (first_node == nullptr)
        {
            first_node = new_node;
        }
        else
        {
            Node<T> *current = first_node;
            while (current->next != nullptr)
            {
                current = current->next;
            }
            current->next = new_node;
        }

        size++;
    }

    Node<T> *get_node_at_index(int index)
    {
        if (index < 0 || index >= size)
        {
            return nullptr;
        }

        Node<T> *current = first_node;
        for (int i = 0; i < index; i++)
        {
            current = current->next;
        }
        return current;
    }

    // TODO: determine what should the input of the method be and implement it
    void set_index(int index, T item)
    {
        Node<T> *node = get_node_at_index(index);
        if (node != nullptr)
        {
            node->item = item;
        }
    }

    void display()
    {
        Node<T> *current = first_node;
        while (current != nullptr)
        {
            cout << current->item;
            if (current->next != nullptr)
            {
                cout << " -> ";
            }
            current = current->next;
        }
        cout << endl;
    }
};

/// Test the linked list implementation
int main()
{
    LinkedList<int> list;
    list.append(10);
    list.append(20);
    list.append(30);

    cout << "Linked List: ";
    list.display();

    list.set_index(1, 25);
    cout << "Linked List after setting index 1 to 25: ";
    list.display();

    cout << "Item at index 2: " << list.get_node_at_index(2)->item << endl;

    // Test with a different type: string
    LinkedList<string> str_list;
    str_list.append("apple");
    str_list.append("banana");
    str_list.append("cherry");

    cout << "\nString Linked List: ";
    str_list.display();

    str_list.set_index(0, "avocado");
    cout << "After setting index 0 to 'avocado': ";
    str_list.display();

    // Test with a different type: double
    LinkedList<double> dbl_list;
    dbl_list.append(1.1);
    dbl_list.append(2.2);
    dbl_list.append(3.3);

    cout << "\nDouble Linked List: ";
    dbl_list.display();
    cout << "Size: " << dbl_list.size << endl;

    return 0;
}