#include <iostream>
#include <random>
#include <vector>
#include <string>
#include <map>
#include <algorithm>
#include <iomanip>
#include <cmath>
#include <climits>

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

// ============================================================================
//                              TEST HARNESS
// ============================================================================
// Everything below this line is testing scaffolding written by me; the BSH
// implementation above is unchanged. Run with:  ./bsh test
// ----------------------------------------------------------------------------

static int TESTS_RUN = 0;
static int TESTS_PASSED = 0;

void check(bool condition, const string &label)
{
    TESTS_RUN++;
    if (condition)
    {
        TESTS_PASSED++;
        cout << "  [PASS] " << label << endl;
    }
    else
    {
        cout << "  [FAIL] " << label << endl;
    }
}

void banner(const string &title)
{
    cout << "\n================================================================\n";
    cout << " " << title << "\n";
    cout << "================================================================" << endl;
}

// ---------------------------------------------------------------- printing --
// Sideways tree printer: right subtree on top, left subtree below, so the
// picture reads like a normal tree rotated 90 degrees anticlockwise.
template <typename T>
void print_tree(Node<T> *node, int depth = 0, string tag = "root")
{
    if (node == nullptr)
        return;
    print_tree(node->right, depth + 1, "R");
    cout << string(depth * 8, ' ') << tag << "-> (k=" << node->key
         << ", " << node->value << ", p=" << node->priority << ")" << endl;
    print_tree(node->left, depth + 1, "L");
}

template <typename T>
void show(BinarySearchTree<T> &bst, const string &caption)
{
    cout << "\n--- " << caption << " ---" << endl;
    if (bst.root == nullptr)
        cout << "(empty tree)" << endl;
    else
        print_tree(bst.root);
}

// -------------------------------------------------------------- validation --
// A single walk of the tree that checks all three invariants at once:
//   1. BST ordering on keys (duplicates are inserted left, so left <= key)
//   2. Max-heap ordering on priorities
//   3. Every child's parent pointer actually points back at its parent
template <typename T>
struct Validation
{
    int size = 0;
    int height = 0;
    vector<string> errors;
    bool ok() const { return errors.empty(); }
};

template <typename T>
void _validate(Node<T> *node, Node<T> *expected_parent, long long lo, long long hi,
               int depth, Validation<T> &v)
{
    if (node == nullptr)
        return;
    v.size++;
    v.height = max(v.height, depth);

    if (node->parent != expected_parent)
        v.errors.push_back("broken parent pointer at key " + to_string(node->key));
    if (node->key < lo || node->key > hi)
        v.errors.push_back("BST ordering violated at key " + to_string(node->key));
    if (expected_parent != nullptr && expected_parent->priority < node->priority)
        v.errors.push_back("heap property violated at key " + to_string(node->key) +
                           " (p=" + to_string(node->priority) + " above parent p=" +
                           to_string(expected_parent->priority) + ")");

    // NOTE on duplicates: insertion sends an equal key left, but a later
    // rotation can lift that node above its parent and push the parent into
    // the right subtree, so an equal key can legitimately end up on either
    // side. The invariant that actually matters is that an in-order walk is
    // non-decreasing, so the bounds below are inclusive on both sides.
    _validate(node->left, node, lo, (long long)node->key, depth + 1, v);
    _validate(node->right, node, (long long)node->key, hi, depth + 1, v);
}

template <typename T>
Validation<T> validate(BinarySearchTree<T> &bst)
{
    Validation<T> v;
    if (bst.root != nullptr && bst.root->parent != nullptr)
        v.errors.push_back("root has a non-null parent pointer");
    _validate(bst.root, (Node<T> *)nullptr, LLONG_MIN, LLONG_MAX, 1, v);
    return v;
}

template <typename T>
void inorder_keys(Node<T> *node, vector<int> &out)
{
    if (node == nullptr)
        return;
    inorder_keys(node->left, out);
    out.push_back(node->key);
    inorder_keys(node->right, out);
}

// Reports the first invariant failure (if any) as a readable string.
template <typename T>
string invariant_report(BinarySearchTree<T> &bst)
{
    Validation<T> v = validate(bst);
    if (v.ok())
        return "all invariants hold (size=" + to_string(v.size) +
               ", height=" + to_string(v.height) + ")";
    return v.errors[0];
}

// ============================== TEST 1 ======================================
// The scaffold example, but asserted rather than eyeballed.
void test_scaffold_example()
{
    banner("TEST 1: scaffold example - the tree must restructure itself");

    BinarySearchTree<string> bst;
    bst.insert(3, "a", 8);
    bst.insert(11, "b", 6);
    show(bst, "after inserting a(k=3,p=8) and b(k=11,p=6)");
    check(bst.root->value == "a", "a is root before c arrives");

    bst.insert(8, "c", 10);
    show(bst, "after inserting c(k=8,p=10) - c has the highest priority so far");
    check(bst.root->value == "c", "c rotated up to become the new root");
    check(bst.root->left->value == "a", "a is c's left child");
    check(bst.root->right->value == "b", "b is c's right child");

    bst.insert(7, "d", 5);
    bst.insert(9, "e", 4);
    bst.insert(5, "f", 2);
    show(bst, "final tree (all six nodes)");

    check(bst.root->value == "c", "root is c");
    check(bst.root->left->value == "a", "root->left is a");
    check(bst.root->right->value == "b", "root->right is b");
    check(bst.root->left->right->value == "d", "root->left->right is d");
    check(bst.root->left->right->left->value == "f", "root->left->right->left is f");
    check(bst.root->right->left->value == "e", "root->right->left is e");
    check(validate(bst).ok(), "invariants: " + invariant_report(bst));
}

// ============================== TEST 2 ======================================
// The worked example used in the report, printed step by step.
void test_worked_example()
{
    banner("TEST 2: worked example from the report");

    BinarySearchTree<string> bst;
    int keys[5] = {1, 5, 3, 2, 4};
    string vals[5] = {"a", "b", "c", "d", "e"};
    int pri[5] = {4, 9, 6, 8, 11};

    for (int i = 0; i < 5; i++)
    {
        bst.insert(keys[i], vals[i], pri[i]);
        show(bst, "step " + to_string(i + 1) + ": inserted (" + to_string(keys[i]) +
                      ": \"" + vals[i] + "\") with priority " + to_string(pri[i]));
        check(validate(bst).ok(), "step " + to_string(i + 1) + " -> " + invariant_report(bst));
    }

    // e has the highest priority (11) so it must end up at the root
    check(bst.root->value == "e", "e (p=11) is the final root");
    check(bst.root->left->value == "d", "d (p=8) is e's left child");
    check(bst.root->right->value == "b", "b (p=9) is e's right child");
    check(bst.root->left->left->value == "a", "a (p=4) is d's left child");
    check(bst.root->left->right->value == "c", "c (p=6) is d's right child");

    vector<int> keys_inorder;
    inorder_keys(bst.root, keys_inorder);
    bool sorted_ok = is_sorted(keys_inorder.begin(), keys_inorder.end());
    check(sorted_ok, "in-order traversal is sorted (BST property preserved)");
}

// ============================== TEST 3 ======================================
// Search / update, including keys that are not present.
void test_search_and_update()
{
    banner("TEST 3: search and update");

    BinarySearchTree<string> bst;
    int keys[7] = {50, 30, 70, 20, 40, 60, 80};
    for (int i = 0; i < 7; i++)
        bst.insert(keys[i], "v" + to_string(keys[i]));

    bool all_found = true;
    for (int i = 0; i < 7; i++)
    {
        Node<string> *n = bst.search(keys[i]);
        if (n == nullptr || n->value != "v" + to_string(keys[i]))
            all_found = false;
    }
    check(all_found, "every inserted key is found with the right value");

    check(bst.search(999) == nullptr, "searching a missing key returns nullptr");
    check(bst.search(-1) == nullptr, "searching a negative missing key returns nullptr");

    bst.update(30, "updated");
    check(bst.search(30)->value == "updated", "update overwrites the value of an existing key");

    int before = validate(bst).size;
    bst.update(35, "inserted-by-update");
    Validation<string> after = validate(bst);
    check(after.size == before + 1, "update on a missing key inserts it instead");
    check(bst.search(35)->value == "inserted-by-update", "the update-inserted node is searchable");
    check(after.ok(), "invariants after updates: " + invariant_report(bst));
}

// ============================== TEST 4 ======================================
// Every shape of removal, one at a time, validating after each.
void test_removal_cases()
{
    banner("TEST 4: removal - leaf, one child, two children, root, missing");

    BinarySearchTree<string> bst;
    // Priorities chosen so the shape is predictable
    bst.insert(50, "root", 100);
    bst.insert(25, "left", 90);
    bst.insert(75, "right", 80);
    bst.insert(10, "leaf", 50);
    bst.insert(30, "leaf2", 40);
    bst.insert(60, "onechild", 70);
    bst.insert(55, "grandchild", 60);
    show(bst, "starting tree");

    bst.remove(999);
    check(validate(bst).size == 7, "removing a key that is not in the tree is a no-op");

    bst.remove(10); // leaf
    check(bst.search(10) == nullptr && validate(bst).ok(), "removed a leaf: " + invariant_report(bst));

    bst.remove(60); // one child (55 hangs below it)
    check(bst.search(60) == nullptr && bst.search(55) != nullptr,
          "removed a node with one child, its subtree survived");
    check(validate(bst).ok(), "invariants after one-child removal: " + invariant_report(bst));

    bst.remove(25); // two children
    show(bst, "after removing 25 (two children)");
    check(bst.search(25) == nullptr && bst.search(30) != nullptr,
          "removed a node with two children, descendants survived");
    check(validate(bst).ok(), "invariants after two-child removal: " + invariant_report(bst));

    bst.remove(50); // the root
    show(bst, "after removing the root (50)");
    check(bst.search(50) == nullptr, "root was removed");
    check(bst.root != nullptr && bst.root->parent == nullptr, "a new root took over with a null parent");
    check(validate(bst).ok(), "invariants after root removal: " + invariant_report(bst));

    // Drain the tree completely
    int remaining[3] = {30, 55, 75};
    for (int i = 0; i < 3; i++)
        bst.remove(remaining[i]);
    check(bst.root == nullptr, "removing every key leaves an empty tree");
    bst.remove(1);
    check(bst.root == nullptr, "removing from an empty tree does not crash");
}

// ============================== TEST 5 ======================================
// Duplicate keys.
void test_duplicates()
{
    banner("TEST 5: duplicate keys");

    BinarySearchTree<string> bst;
    bst.insert(7, "first", 30);
    bst.insert(7, "second", 90);
    bst.insert(7, "third", 60);
    show(bst, "three nodes all with key 7");

    Validation<string> v = validate(bst);
    check(v.size == 3, "all three duplicates are stored");
    check(v.ok(), "duplicates keep the invariants: " + invariant_report(bst));

    vector<int> walk;
    inorder_keys(bst.root, walk);
    check(is_sorted(walk.begin(), walk.end()),
          "in-order walk is still non-decreasing with duplicates present");

    bst.remove(7);
    check(validate(bst).size == 2, "removing key 7 deletes exactly one of the duplicates");
    check(validate(bst).ok(), "invariants after removing a duplicate: " + invariant_report(bst));
    bst.remove(7);
    bst.remove(7);
    check(bst.root == nullptr, "repeated removal clears all duplicates of key 7");
}

// ============================== TEST 6 ======================================
// The point of the whole exercise: adversarial insertion orders.
void test_adversarial_insertion_order()
{
    banner("TEST 6: sorted insertion order - the case that breaks a plain BST");

    const int N = 10000;
    mt19937 gen(12345); // fixed seed so this run is reproducible
    uniform_int_distribution<int> dist(1, 1000000);

    // A plain BST is simulated by giving every new node the lowest priority so
    // far, which means no rotation ever fires and the node stays where BST
    // insertion put it.
    BinarySearchTree<string> plain;
    for (int i = 1; i <= N; i++)
        plain.insert(i, "x", N - i + 1);

    BinarySearchTree<string> bsh;
    for (int i = 1; i <= N; i++)
        bsh.insert(i, "x", dist(gen));

    int plain_h = validate(plain).height;
    int bsh_h = validate(bsh).height;
    double log2n = log2((double)N);

    cout << "\n  Inserting the keys 1.." << N << " in ascending order:" << endl;
    cout << "    plain BST height (no rotations) : " << plain_h << endl;
    cout << "    BSH height (random priorities)  : " << bsh_h << endl;
    cout << "    log2(n)                         : " << fixed << setprecision(2) << log2n << endl;
    cout << "    BSH height / log2(n)            : " << fixed << setprecision(2)
         << (bsh_h / log2n) << endl;

    check(plain_h == N, "plain BST degenerates into a linked list of height " + to_string(N));
    check(bsh_h < 5 * log2n, "BSH stays within 5*log2(n) = " + to_string((int)(5 * log2n)) +
                                 " (actual " + to_string(bsh_h) + ")");
    check(validate(bsh).ok(), "invariants on 10k sorted inserts: " + invariant_report(bsh));
}

// ============================== TEST 7 ======================================
// Height scaling across several sizes.
void test_height_scaling()
{
    banner("TEST 7: height scaling with random priorities");

    cout << "\n     n      height   log2(n)   ratio" << endl;
    cout << "  ----------------------------------" << endl;

    bool all_good = true;
    int sizes[4] = {100, 1000, 10000, 100000};
    for (int s = 0; s < 4; s++)
    {
        int n = sizes[s];
        mt19937 gen(777 + s);
        uniform_int_distribution<int> dist(1, 100000000);
        BinarySearchTree<string> bst;
        for (int i = 1; i <= n; i++)
            bst.insert(i, "x", dist(gen));

        Validation<string> v = validate(bst);
        double l = log2((double)n);
        cout << "  " << setw(7) << n << setw(9) << v.height
             << setw(10) << fixed << setprecision(2) << l
             << setw(8) << fixed << setprecision(2) << (v.height / l) << endl;
        if (!v.ok() || v.size != n || v.height > 5 * l)
            all_good = false;
    }
    check(all_good, "height stays a small constant multiple of log2(n) at every size");
}

// ============================== TEST 8 ======================================
// Randomised stress test against std::map as a reference model.
void test_stress_against_reference()
{
    banner("TEST 8: randomised stress test vs std::map (invariants checked every op)");

    const int OPS = 3000;
    mt19937 gen(2024);
    uniform_int_distribution<int> key_dist(1, 300);
    uniform_int_distribution<int> op_dist(0, 99);

    BinarySearchTree<string> bst;
    map<int, string> model;

    bool invariants_ok = true;
    bool contents_ok = true;
    bool search_ok = true;
    int inserts = 0, removals = 0, updates = 0;

    for (int i = 0; i < OPS; i++)
    {
        int key = key_dist(gen);
        int op = op_dist(gen);

        if (op < 50) // insert (skip if present, to keep keys unique for the model)
        {
            if (model.find(key) == model.end())
            {
                string val = "v" + to_string(i);
                bst.insert(key, val);
                model[key] = val;
                inserts++;
            }
        }
        else if (op < 85) // remove
        {
            bst.remove(key);
            model.erase(key);
            removals++;
        }
        else // update
        {
            string val = "u" + to_string(i);
            bst.update(key, val);
            model[key] = val;
            updates++;
        }

        // 1. structural invariants after every single operation
        Validation<string> v = validate(bst);
        if (!v.ok() || v.size != (int)model.size())
            invariants_ok = false;

        // 2. in-order traversal must equal the model's sorted key list
        vector<int> got;
        inorder_keys(bst.root, got);
        vector<int> want;
        for (map<int, string>::iterator it = model.begin(); it != model.end(); ++it)
            want.push_back(it->first);
        if (got != want)
            contents_ok = false;

        if (!invariants_ok || !contents_ok)
            break;
    }

    // 3. every key in the model is searchable with the right value, and nothing else is
    for (map<int, string>::iterator it = model.begin(); it != model.end(); ++it)
    {
        Node<string> *n = bst.search(it->first);
        if (n == nullptr || n->value != it->second)
            search_ok = false;
    }
    for (int k = 1; k <= 300; k++)
        if (model.find(k) == model.end() && bst.search(k) != nullptr)
            search_ok = false;

    cout << "\n  " << OPS << " random operations: " << inserts << " inserts, "
         << removals << " removals, " << updates << " updates" << endl;
    cout << "  final size: " << validate(bst).size << " nodes, height "
         << validate(bst).height << endl;

    check(invariants_ok, "BST + heap + parent-pointer invariants held after all 3000 operations");
    check(contents_ok, "in-order traversal matched std::map after every operation");
    check(search_ok, "search agrees with std::map on present and absent keys");
}

// ============================== TEST 9 ======================================
// Insert-then-delete-everything, repeated, to catch pointer corruption.
void test_insert_remove_everything()
{
    banner("TEST 9: build and completely dismantle the tree, 20 times");

    mt19937 gen(99);
    bool ok = true;
    for (int round = 0; round < 20; round++)
    {
        const int N = 200;
        vector<int> keys;
        for (int i = 0; i < N; i++)
            keys.push_back(i);
        shuffle(keys.begin(), keys.end(), gen);

        BinarySearchTree<string> bst;
        for (int i = 0; i < N; i++)
        {
            bst.insert(keys[i], "v");
            if (!validate(bst).ok())
                ok = false;
        }
        if (validate(bst).size != N)
            ok = false;

        shuffle(keys.begin(), keys.end(), gen);
        for (int i = 0; i < N; i++)
        {
            bst.remove(keys[i]);
            Validation<string> v = validate(bst);
            if (!v.ok() || v.size != N - i - 1)
                ok = false;
        }
        if (bst.root != nullptr)
            ok = false;
    }
    check(ok, "20 rounds of 200 inserts + 200 removals, validated after every single step");
}

// ============================= TEST 10 ======================================
// Determinism: the shape depends only on the (key, priority) set, not the
// insertion order. This is the property that makes the structure predictable.
void test_shape_is_order_independent()
{
    banner("TEST 10: tree shape depends on priorities, not insertion order");

    int keys[6] = {3, 11, 8, 7, 9, 5};
    int pri[6] = {8, 6, 10, 5, 4, 2};

    vector<int> order;
    for (int i = 0; i < 6; i++)
        order.push_back(i);

    vector<int> reference;
    bool all_same = true;
    mt19937 gen(5);

    for (int trial = 0; trial < 50; trial++)
    {
        BinarySearchTree<string> bst;
        for (int i = 0; i < 6; i++)
            bst.insert(keys[order[i]], "v", pri[order[i]]);

        // Serialise the shape as a pre-order walk of (key, priority)
        vector<int> shape;
        vector<Node<string> *> stack;
        stack.push_back(bst.root);
        while (!stack.empty())
        {
            Node<string> *n = stack.back();
            stack.pop_back();
            if (n == nullptr)
            {
                shape.push_back(-1);
                continue;
            }
            shape.push_back(n->key);
            stack.push_back(n->right);
            stack.push_back(n->left);
        }

        if (trial == 0)
            reference = shape;
        else if (shape != reference)
            all_same = false;

        shuffle(order.begin(), order.end(), gen);
    }
    check(all_same, "50 different insertion orders of the same 6 nodes all produced the same tree");
}

int run_test_suite()
{
    cout << "\n#################################################################" << endl;
    cout << "#           BINARY SEARCH HEAP (BSH) - TEST SUITE               #" << endl;
    cout << "#################################################################" << endl;

    test_scaffold_example();
    test_worked_example();
    test_search_and_update();
    test_removal_cases();
    test_duplicates();
    test_adversarial_insertion_order();
    test_height_scaling();
    test_stress_against_reference();
    test_insert_remove_everything();
    test_shape_is_order_independent();

    banner("SUMMARY");
    cout << "  " << TESTS_PASSED << " / " << TESTS_RUN << " checks passed" << endl;
    if (TESTS_PASSED == TESTS_RUN)
        cout << "  ALL TESTS PASSED" << endl;
    else
        cout << "  *** " << (TESTS_RUN - TESTS_PASSED) << " FAILURES ***" << endl;
    cout << endl;
    return (TESTS_PASSED == TESTS_RUN) ? 0 : 1;
}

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
    (void)argv;
    if (argc == 2)
        return ontrack_test();
    // Run my own test suite with:  ./bsh test suite
    if (argc >= 3)
        return run_test_suite();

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