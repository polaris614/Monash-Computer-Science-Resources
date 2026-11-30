#pragma once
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
    Node<T> *last_node = nullptr;

    int size = 0;

    void append(T item)
    {
        Node<T> *new_node = new Node<T>();
        new_node->item = item;
        new_node->next = nullptr;

        if (first_node == nullptr)
        {
            first_node = new_node;
            last_node = new_node;
        }
        else
        {
            last_node->next = new_node;
            last_node = new_node;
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

// Binary Search Tree
template <typename T>
struct BSTNode
{
    T item;
    BSTNode<T> *left = nullptr;
    BSTNode<T> *right = nullptr;

    bool has_left() { return left != nullptr; }
    bool has_right() { return right != nullptr; }
    bool is_leaf() { return !has_left() && !has_right(); }
};

template <typename T>
struct BST
{
    BSTNode<T> *root = nullptr;
    int size = 0;

    // Returns a pointer to the matching item or nullptr if not present
    T *search(T item)
    {
        return _search_helper(root, item);
    }

    T *_search_helper(BSTNode<T> *current_node, T item)
    {
        if (current_node == nullptr)
        {
            return nullptr;
        }

        bool equal = !(current_node->item < item) && !(current_node->item > item);

        if (equal)
        {
            return &(current_node->item);
        }
        if (item > current_node->item)
        {
            return _search_helper(current_node->right, item);
        }
        else
        {
            return _search_helper(current_node->left, item);
        }
    }

    void insert(T item)
    {
        if (root == nullptr)
        {
            root = new BSTNode<T>();
            root->item = item;
            size++;
            return;
        }
        _insert_helper(root, item);
    }

    void _insert_helper(BSTNode<T> *current_node, T item)
    {
        if (item > current_node->item)
        {
            if (current_node->right == nullptr)
            {
                current_node->right = new BSTNode<T>();
                current_node->right->item = item;
                size++;
                return;
            }
            _insert_helper(current_node->right, item);
        }
        else
        {
            if (current_node->left == nullptr)
            {
                current_node->left = new BSTNode<T>();
                current_node->left->item = item;
                size++;
                return;
            }
            _insert_helper(current_node->left, item);
        }
    }

    void delete_item(T item)
    {
        if (root == nullptr)
        {
            throw "Item not found, the tree is empty";
        }
        _delete_helper(nullptr, root, item);
    }

    void _delete_helper(BSTNode<T> *parent_node, BSTNode<T> *current_node, T item)
    {
        bool equal = !(current_node->item < item) && !(current_node->item > item);

        if (equal)
        {
            if (current_node->is_leaf())
            {
                delete current_node;
                if (parent_node == nullptr)
                {
                    root = nullptr;
                }
                else if (parent_node->left == current_node)
                {
                    parent_node->left = nullptr;
                }
                else if (parent_node->right == current_node)
                {
                    parent_node->right = nullptr;
                }
                size--;
            }
            else if (current_node->has_left() && !current_node->has_right())
            {
                if (parent_node == nullptr)
                {
                    root = current_node->left;
                }
                else if (parent_node->left == current_node)
                {
                    parent_node->left = current_node->left;
                }
                else
                {
                    parent_node->right = current_node->left;
                }
                delete current_node;
                size--;
            }
            else if (!current_node->has_left() && current_node->has_right())
            {
                if (parent_node == nullptr)
                {
                    root = current_node->right;
                }
                else if (parent_node->left == current_node)
                {
                    parent_node->left = current_node->right;
                }
                else
                {
                    parent_node->right = current_node->right;
                }
                delete current_node;
                size--;
            }
            else
            {
                BSTNode<T> *successor = successor_of(current_node);
                T successor_item = successor->item;
                delete_item(successor_item);
                current_node->item = successor_item;
            }
            return;
        }

        if (item < current_node->item)
        {
            if (!current_node->has_left())
            {
                throw "Item not found";
            }
            _delete_helper(current_node, current_node->left, item);
        }
        else
        {
            if (!current_node->has_right())
            {
                throw "Item not found";
            }
            _delete_helper(current_node, current_node->right, item);
        }
    }

    BSTNode<T> *successor_of(BSTNode<T> *node)
    {
        node = node->right;
        while (node->has_left())
        {
            node = node->left;
        }
        return node;
    }

    void build_from_sorted(T arr[], int n)
    {
        root = _build_helper(arr, 0, n - 1);
        size = n;
    }

    BSTNode<T> *_build_helper(T arr[], int low, int high)
    {
        if (low > high)
        {
            return nullptr;
        }

        int mid = low + (high - low) / 2;
        BSTNode<T> *node = new BSTNode<T>();
        node->item = arr[mid];
        node->left = _build_helper(arr, low, mid - 1);
        node->right = _build_helper(arr, mid + 1, high);
        return node;
    }

    T *find_smallest_greater_than(T threshold)
    {
        return _find_smallest_greater_than_helper(root, threshold, nullptr);
    }

    T *_find_smallest_greater_than_helper(BSTNode<T> *current_node, T threshold, T *best_so_far)
    {
        if (current_node == nullptr)
        {
            return best_so_far;
        }

        if (current_node->item > threshold)
        {
            return _find_smallest_greater_than_helper(current_node->left, threshold, &(current_node->item));
        }
        else
        {
            return _find_smallest_greater_than_helper(current_node->right, threshold, best_so_far);
        }
    }
};