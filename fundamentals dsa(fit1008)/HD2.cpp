#include <iostream>
#include <random>

using namespace std;

template <typename T>
struct Node
{
    int key;
    T value;
    int priority;
    Node<T> *left = nullptr;
    Node<T> *right = nullptr;
    Node<T> *parent = nullptr;

    inline static mt19937 gen{random_device{}()};

    Node(int k, T v, int p = -1) : key{k}, value{v}
    {
        priority = (p >= 0) ? p : uniform_int_distribution<int>(1, 10000)(gen);
    }

    bool has_left()
    {
        // if left is something other than null, that means there is a child
        return left != nullptr;
    }

    bool has_right()
    {
        return right != nullptr;
    }

    bool has_parent()
    {
        return parent != nullptr;
    }

    bool is_leaf()
    {
        // If it doesn't have a left child and it doesn't have a right child, it
        // must be a leaf node.
        return !has_left() && !has_right();
    }
};

template <typename T>
struct BinarySearchTree
{
    Node<T> *root = nullptr;

    BinarySearchTree() = default; // declaring because we will use constructor that takes argument later
    // The tree owns its node so copying it would lead to double delete
    BinarySearchTree(const BinarySearchTree &) = delete;
    BinarySearchTree &operator=(const BinarySearchTree &) = delete;
    ~BinarySearchTree() { _destroy(root); } // _destroy() is used to delete that node(parent) and everything below(children), children must get deleted before parent

    void _destroy(Node<T> *node)
    {
        if (node == nullptr)
        {
            return;
        }
        _destroy(node->left);
        _destroy(node->right);
        delete node;
    }

    /// Return the node in the tree with this value. If there is no such node, return nullptr.
    Node<T> *search(int key)
    {
        return _search_helper(root, key);
    }

    Node<T> *_search_helper(Node<T> *current_node, int key)
    {
        // Ordinary BST search, each recursive call moves down one level of tree, worst case: O(h) h is tree's height
        if (current_node == nullptr) // base case, not found
            return nullptr;
        if (key == current_node->key) // key found, return that node
            return current_node;
        if (key < current_node->key) // go left, key is smaller than current node key
            return _search_helper(current_node->left, key);
        return _search_helper(current_node->right, key); // otherwise go right
    }

    void insert(int key, T value, int priority = -1)
    {
        Node<T> *val = new Node<T>(key, value, priority);
        // First, if the tree is empty, just make this the root node
        if (root == nullptr)
        {
            root = val;
            return;
        }
        // Again, I need a helper function to handle my recursion input
        return _insert_helper(root, val);
    }

    void _insert_helper(Node<T> *current_node, Node<T> *inserting)
    {
        // normal BST insertion while ignoring priorities, walk down until the side needed is empty
        // then attach the new node there as a leaf
        // equal keys go left,
        if (inserting->key <= current_node->key)
        {
            if (current_node->has_left())
            {
                return _insert_helper(current_node->left, inserting);
            }
            current_node->left = inserting;
        }
        else
        {
            if (current_node->has_right())
            {
                return _insert_helper(current_node->right, inserting);
            }
            current_node->right = inserting;
        }
        inserting->parent = current_node;

        // while the new node beats its parent's priority, rotate it above the parent
        // Each rotation moves it up one level so there are at most h rotations
        while (inserting->has_parent() && inserting->priority > inserting->parent->priority)
        {
            _rotate_up(inserting);
        }
    }

    void remove(int key)
    {
        return _remove_helper(root, key);
    }

    void _remove_helper(Node<T> *current_node, int key)
    {
        // find the node using ordinary BST search
        if (current_node == nullptr)
            return;
        if (key < current_node->key)
            return _remove_helper(current_node->left, key);
        if (key > current_node->key)
            return _remove_helper(current_node->right, key);

        // after finding,

        while (current_node->has_left() && current_node->has_right())
        {
            if (current_node->left->priority >= current_node->right->priority)
            {
                _rotate_up(current_node->left); // right rotation
            }
            else
            {
                _rotate_up(current_node->right); // left rotation
            }
        }

        // easy case: only 0 or 1 child
        Node<T> *child;
        if (current_node->has_left())
        {
            child = current_node->left;
        }
        else
        {
            child = current_node->right;
        }
        _replace_child(current_node->parent, current_node, child);
        delete current_node;
    }

    void update(int key, T value)
    {
        Node<T> *node = search(key);
        if (node)
            node->value = value;
        else
            insert(key, value);
    }

    // Roate child one level up above its parent while keeping the BST in order
    // child is a left child -> right rotation at parent
    // child is a right child -> left rotation at parent

    void _rotate_up(Node<T> *child)
    {
        Node<T> *par = child->parent;
        Node<T> *grand = par->parent;

        if (par->left == child)
        {
            par->left = child->right; // right rotation at par, the child right subtree move across to par

            if (child->has_right())
            {
                child->right->parent = par; // update parent pointer to match, skip if its child's child is empty
            }
            child->right = par; // this makes par the right child of "child"
        }
        else
        {
            par->right = child->left;
            if (child->has_left())
                child->left->parent = par;
            child->left = par;
        }
        par->parent = child;               // par's parent pointer is updated to match
        _replace_child(grand, par, child); // grand now points to child instead of par, and child->parent = grand
    }

    // Put 'new_child' where 'old_child' was under 'parent' (nullptr parent = root)
    void _replace_child(Node<T> *parent, Node<T> *old_child, Node<T> *new_child)
    {
        if (parent == nullptr)
            root = new_child;
        else if (parent->left == old_child)
            parent->left = new_child;
        else
            parent->right = new_child;
        if (new_child != nullptr)
            new_child->parent = parent;
    }
};

int ontrack_test()
{
    // Ontrack tests, do not change
    BinarySearchTree<string> bst;
    Node<string> *context_node = nullptr;
    string menu = "0. Show this menu\n1. Insert a key\n2. Update a key\n3. Search for a key\n4. Remove a key\n5. Exit";
    int command = 0;
    while (command != 5)
    {
        if (command == 0)
        {
            cout << menu << endl;
        }
        else if (command == 1)
        {
            // insert
            int key;
            string value;
            int priority;
            cout << "Enter key, value, priority: " << endl;
            cin >> key;
            cin >> value;
            cin >> priority;
            bst.insert(key, value, priority);
        }
        else if (command == 2)
        {
            // update
            int key;
            string value;
            cout << "Enter key, value: " << endl;
            cin >> key;
            cin >> value;
            bst.update(key, value);
        }
        else if (command == 3)
        {
            // search
            cout << "Enter key to search: " << endl;
            int key;
            cin >> key;
            context_node = bst.search(key);
            if (context_node)
            {
                cout << "Found node (" << context_node->key << ", " << context_node->value << ", " << context_node->priority << ")\n";
                cout << "Parent: " << (context_node->parent ? to_string(context_node->parent->key) : "nullptr") << " Left: " << (context_node->left ? to_string(context_node->left->key) : "nullptr") << " Right: " << (context_node->right ? to_string(context_node->right->key) : "nullptr") << endl;
            }
            else
                cout << "Could not find node with key: " << key << endl;
        }
        else if (command == 4)
        {
            // remove
            cout << "Enter key to remove: " << endl;
            int key;
            cin >> key;
            bst.remove(key);
        }
        cout << "Enter command (0-5)" << endl;
        if (!(cin >> command))
        {
            cout << "ERROR: could not read command" << endl;
            return 1;
        }
    }
    return 0;
}

int main(int argc, char **argv)
{
    if (argc == 2)
        return ontrack_test();

    BinarySearchTree<string> bst;
    bst.insert(3, "a", 8);
    bst.insert(11, "b", 6);
    bst.insert(8, "c", 10);
    // At this point, c should be the root, and a/b should be left/right
    cerr << "Root: (" << bst.root->value << ", " << bst.root->priority << ")" << endl;
    cerr << "Left: (" << bst.root->left->value << ", " << bst.root->left->priority << ")" << endl;
    cerr << "Right: (" << bst.root->right->value << ", " << bst.root->right->priority << ")" << endl;
    bst.insert(7, "d", 5);
    bst.insert(9, "e", 4);
    bst.insert(5, "f", 2);
    // Now we should see the final structure of the tree.
    cerr << "===" << endl;
    cerr << "Root: (" << bst.root->value << ", " << bst.root->priority << ")" << endl;                                                    // c
    cerr << "Left: (" << bst.root->left->value << ", " << bst.root->left->priority << ")" << endl;                                        // a
    cerr << "Right: (" << bst.root->right->value << ", " << bst.root->right->priority << ")" << endl;                                     // b
    cerr << "Left->Right: (" << bst.root->left->right->value << ", " << bst.root->left->right->priority << ")" << endl;                   // d
    cerr << "Left->Right->Left: (" << bst.root->left->right->left->value << ", " << bst.root->left->right->left->priority << ")" << endl; // f
    cerr << "Right->Left: (" << bst.root->right->left->value << ", " << bst.root->right->left->priority << ")" << endl;                   // e

    return 0;
}