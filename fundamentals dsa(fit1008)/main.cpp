// Binary Search Heap (BSH / "treap")
//
// A BST ordered by `key` that is also a max-heap on `priority`:
//   left child:  key <= parent key,  priority <= parent priority
//   right child: key >  parent key,  priority <= parent priority
// Each operation walks down one root-to-leaf path and then does at most O(h)
// rotations of O(1) each, so search, insert, remove and update are all O(h).
//
// Build:        g++ -std=c++17 -Wall -Wextra -o bsh main.cpp
// Test suite:   g++ -std=c++17 -Wall -Wextra -DBSH_TESTS -o bsh_tests main.cpp && ./bsh_tests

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
    long rotation_count = 0; // total rotations performed (used by the tests)

    BinarySearchTree() = default;
    // The tree owns its nodes, so copying it would lead to a double delete.
    BinarySearchTree(const BinarySearchTree &) = delete;
    BinarySearchTree &operator=(const BinarySearchTree &) = delete;
    ~BinarySearchTree() { _destroy(root); }

    void _destroy(Node<T> *node)
    {
        if (node == nullptr)
            return;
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
        // Ordinary BST search: priorities play no part. One level per call -> O(h).
        if (current_node == nullptr) // base case, not found
            return nullptr;
        if (key == current_node->key) // key found, return that node
            return current_node;
        if (key < current_node->key) // go left if key smaller than current node key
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
        // Step 1: normal BST insertion, ignoring priorities. Walk down until the
        // side we need is empty, then attach the new node there as a leaf.
        // (Equal keys go left, matching "left edge: k_p >= k_c". With duplicate keys a
        // later rotation can still leave an equal key on a right edge; search and
        // remove are unaffected because they stop at the first matching key.)
        if (inserting->key <= current_node->key)
        {
            if (current_node->has_left())
                return _insert_helper(current_node->left, inserting);
            current_node->left = inserting;
        }
        else
        {
            if (current_node->has_right())
                return _insert_helper(current_node->right, inserting);
            current_node->right = inserting;
        }
        inserting->parent = current_node;

        // Step 2: like "sift up" in a heap - while the new node beats its parent's
        // priority, rotate it above the parent. Each rotation moves it up one
        // level, so there are at most h rotations.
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
        // Find the node: ordinary BST search.
        if (current_node == nullptr)
            return; // key not in the tree - nothing to do
        if (key < current_node->key)
            return _remove_helper(current_node->left, key);
        if (key > current_node->key)
            return _remove_helper(current_node->right, key);

        // Found it. Treat its priority as "minus infinity": the heap property then
        // forces its higher-priority child to be rotated above it, which pushes the
        // node one level down. Repeat until it has at most one child. The child
        // with the larger priority must be the one that moves up, otherwise it
        // would end up below the other child and break the heap order.
        // Each rotation lifts one node off the right edge of the left subtree or
        // the left edge of the right subtree (each at most h long): O(h) rotations.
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

        // Easy case (0 or 1 child): splice the node out by letting its only child
        // (or nullptr) take its place. That child's priority is <= the removed
        // node's, which was <= its parent's, so the heap order still holds.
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

    /* Rotate `child` one level up, above its parent, keeping the BST order.

         child is a LEFT child -> right rotation at p:
               p                c
              / \              / \
             c   C    ==>     A   p
            / \                  / \
           A   B                B   C

         child is a RIGHT child -> left rotation at p (the mirror image).

       Only B changes parent (it stays between c and p in key order), and c takes
       p's old place under the grandparent, or becomes the root. O(1).        */
    void _rotate_up(Node<T> *child)
    {
        Node<T> *par = child->parent;
        Node<T> *grand = par->parent;

        if (par->left == child)
        {                             // right rotation at par
            par->left = child->right; // B moves across to par
            if (child->has_right())
                child->right->parent = par;
            child->right = par;
        }
        else
        {                             // left rotation at par
            par->right = child->left; // B moves across to par
            if (child->has_left())
                child->left->parent = par;
            child->left = par;
        }
        par->parent = child;
        _replace_child(grand, par, child); // hook child in where par used to be
        rotation_count++;
    }

    // Put `new_child` where `old_child` was under `parent` (nullptr parent = root).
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

#ifdef BSH_TESTS
// ============================================================================
//  Extended test suite - only compiled with -DBSH_TESTS, so the normal build
//  (and the Ontrack tests) behave exactly like the scaffold.
// ============================================================================
#include <algorithm>
#include <climits>
#include <cmath>
#include <cstdio>
#include <map>
#include <numeric>
#include <vector>
#include <unistd.h> // isatty, for coloured PASS/FAIL only

namespace bsh_test
{

    const bool colour = isatty(fileno(stdout));
    string paint(const string &s, const char *code)
    {
        return colour ? "\033[" + string(code) + "m" + s + "\033[0m" : s;
    }
    int passed = 0, failed = 0;

    void section(const string &title) { cout << "\n"
                                             << paint(title, "1;36") << "\n"; }

    void check(bool ok, const string &what)
    {
        (ok ? passed : failed)++;
        cout << "  " << (ok ? paint("PASS", "1;32") : paint("FAIL", "1;31")) << "  " << what << "\n";
    }

    // Height = number of nodes on the longest root-to-leaf path (empty tree = 0).
    template <typename T>
    int height(Node<T> *n) { return n ? 1 + max(height(n->left), height(n->right)) : 0; }

    // Compact shape string: key(left,right), '-' for an empty side, e.g. 4(2(1,3),5).
    template <typename T>
    string shape(Node<T> *n)
    {
        if (!n)
            return "-";
        if (n->is_leaf())
            return to_string(n->key);
        return to_string(n->key) + "(" + shape(n->left) + "," + shape(n->right) + ")";
    }

    // Checks every invariant: parent pointers, BST order (left <= key < right, over
    // whole subtrees, not just direct children), heap order, and node count.
    template <typename T>
    void validate_rec(Node<T> *n, Node<T> *parent, long long lo, long long hi,
                      size_t &count, string &err)
    {
        if (!n || !err.empty())
            return;
        count++;
        string at = " at key " + to_string(n->key);
        if (n->parent != parent)
            err = "wrong parent pointer" + at;
        else if (n->key < lo || n->key > hi)
            err = "BST order broken" + at;
        else if (parent && n->priority > parent->priority)
            err = "heap order broken" + at;
        validate_rec(n->left, n, lo, (long long)n->key, count, err);
        validate_rec(n->right, n, (long long)n->key + 1, hi, count, err);
    }

    template <typename T>
    string validate(BinarySearchTree<T> &t, size_t expected_size)
    {
        string err;
        size_t count = 0;
        validate_rec(t.root, (Node<T> *)nullptr, (long long)INT_MIN, (long long)INT_MAX, count, err);
        if (err.empty() && count != expected_size)
            err = "node count " + to_string(count) + ", expected " + to_string(expected_size);
        return err;
    }

    // The one valid BSH for a set of distinct (key, priority) pairs, built directly
    // from the definition: the highest priority is the root, smaller keys form the
    // left subtree, larger keys the right subtree, recursively.
    string canonical_rec(const vector<pair<int, int>> &kp, int lo, int hi)
    {
        if (lo >= hi)
            return "-";
        int best = lo;
        for (int i = lo + 1; i < hi; i++)
            if (kp[i].second > kp[best].second)
                best = i;
        string l = canonical_rec(kp, lo, best), r = canonical_rec(kp, best + 1, hi);
        if (l == "-" && r == "-")
            return to_string(kp[best].first);
        return to_string(kp[best].first) + "(" + l + "," + r + ")";
    }

    string canonical_shape(vector<pair<int, int>> kp)
    { // pairs are (key, priority)
        sort(kp.begin(), kp.end());
        return canonical_rec(kp, 0, (int)kp.size());
    }

    // Prints the tree sideways like the `tree` command, e.g.  e (k=4, p=11)
    template <typename T>
    void print_rec(Node<T> *n, const string &indent, bool last, const char *side)
    {
        cout << indent << (last ? "└─" : "├─") << side << " " << n->value
             << " (k=" << n->key << ", p=" << n->priority << ")\n";
        string next = indent + (last ? "    " : "│   ");
        if (n->left)
            print_rec(n->left, next, n->right == nullptr, "L");
        if (n->right)
            print_rec(n->right, next, true, "R");
    }

    template <typename T>
    void print_tree(BinarySearchTree<T> &t, const string &indent = "      ")
    {
        if (!t.root)
        {
            cout << indent << "(empty)\n";
            return;
        }
        cout << indent << t.root->value << " (k=" << t.root->key << ", p=" << t.root->priority << ")\n";
        if (t.root->left)
            print_rec(t.root->left, indent, t.root->right == nullptr, "L");
        if (t.root->right)
            print_rec(t.root->right, indent, true, "R");
    }

    template <typename T>
    void inorder(Node<T> *n, vector<pair<int, T>> &out)
    {
        if (!n)
            return;
        inorder(n->left, out);
        out.push_back({n->key, n->value});
        inorder(n->right, out);
    }

    // ---------------------------------------------------------------------------
    void test_worked_example()
    {
        section("[1] Worked example: insert (1:a) (5:b) (3:c) (2:d) (4:e) with priorities 4 9 6 8 11");
        BinarySearchTree<string> t;
        int keys[] = {1, 5, 3, 2, 4}, prio[] = {4, 9, 6, 8, 11};
        string vals[] = {"a", "b", "c", "d", "e"};
        long expected_rotations[] = {0, 1, 1, 2, 3};
        bool rotations_ok = true;
        for (int i = 0; i < 5; i++)
        {
            long before = t.rotation_count;
            t.insert(keys[i], vals[i], prio[i]);
            long rotations = t.rotation_count - before;
            rotations_ok = rotations_ok && rotations == expected_rotations[i];
            cout << "  insert (" << keys[i] << ":" << vals[i] << ", p=" << prio[i] << ")  ->  "
                 << rotations << " rotation" << (rotations == 1 ? "" : "s") << "\n";
            print_tree(t);
        }
        check(rotations_ok, "rotations per insert = 0, 1, 1, 2, 3 (as in the report diagrams)");
        check(shape(t.root) == "4(2(1,3),5)", "final tree is e(d(a, c), b)   shape = " + shape(t.root));
        check(validate(t, 5).empty(), "BST order, heap order and parent pointers are all valid");
    }

    void build_scaffold_tree(BinarySearchTree<string> &t)
    {
        t.insert(3, "a", 8);
        t.insert(11, "b", 6);
        t.insert(8, "c", 10);
        t.insert(7, "d", 5);
        t.insert(9, "e", 4);
        t.insert(5, "f", 2);
    }

    void test_removal_cases()
    {
        section("[2] Removal cases on the scaffold tree c(8) a(3) b(11) d(7) e(9) f(5)");
        {
            BinarySearchTree<string> t;
            build_scaffold_tree(t);
            check(shape(t.root) == "8(3(-,7(5,-)),11(9,-))", "scaffold tree built correctly: " + shape(t.root));
        }
        struct Case
        {
            int key;
            string what, expected;
        };
        vector<Case> cases = {
            {5, "remove leaf f(5)", "8(3(-,7),11(9,-))"},
            {7, "remove d(7), one (left) child", "8(3(-,5),11(9,-))"},
            {11, "remove b(11), one (left) child", "8(3(-,7(5,-)),9)"},
            {3, "remove a(3), one (right) child", "8(7(5,-),11(9,-))"},
            {8, "remove root c(8), two children", "3(-,11(7(5,9),-))"},
            {42, "remove missing key 42 (no change)", "8(3(-,7(5,-)),11(9,-))"},
        };
        for (auto &c : cases)
        {
            BinarySearchTree<string> t;
            build_scaffold_tree(t);
            t.remove(c.key);
            size_t n = (c.key == 42) ? 6 : 5;
            check(shape(t.root) == c.expected && validate(t, n).empty(), c.what + "  ->  " + shape(t.root));
        }
        {
            BinarySearchTree<string> t;
            build_scaffold_tree(t);
            cout << "  before remove(8):\n";
            print_tree(t);
            t.remove(8);
            cout << "  after remove(8)  [a rises, then b, then d; c is spliced out]:\n";
            print_tree(t);
            Node<string> *d = t.search(7);
            check(d && d->parent && d->parent->key == 11 && d->left->key == 5 && d->right->key == 9,
                  "after removing the root, search(7) has parent 11, left 5, right 9");
        }
        {
            BinarySearchTree<string> t;
            build_scaffold_tree(t);
            vector<pair<int, int>> kp = {{3, 8}, {11, 6}, {8, 10}, {7, 5}, {9, 4}, {5, 2}};
            bool ok = true;
            for (int key : {8, 3, 11, 7, 9, 5})
            {
                t.remove(key);
                kp.erase(find_if(kp.begin(), kp.end(), [&](auto &p)
                                 { return p.first == key; }));
                ok = ok && shape(t.root) == canonical_shape(kp) && validate(t, kp.size()).empty();
            }
            check(ok && t.root == nullptr, "remove all six keys one by one: valid after each, ends empty");
            t.remove(8);
            check(t.root == nullptr && t.search(8) == nullptr, "remove/search on an empty tree are safe");
        }
        {
            BinarySearchTree<string> t;
            build_scaffold_tree(t);
            t.update(7, "D");
            t.update(20, "g"); // missing key -> inserted with a random priority
            check(t.search(7)->value == "D" && t.search(20) && t.search(20)->value == "g" &&
                      validate(t, 7).empty(),
                  "update changes a value in place; update of a missing key inserts it");
        }
    }

    void test_unique_shape()
    {
        section("[3] Unique shape: with distinct priorities there is exactly one valid tree");
        mt19937 rng(12345);
        int trials = 300, checks = 0;
        bool ok = true;
        string msg;
        for (int trial = 0; trial < trials && ok; trial++)
        {
            int n = 1 + rng() % 120;
            vector<int> key_pool(1000), prio_pool(10000);
            iota(key_pool.begin(), key_pool.end(), -500);
            iota(prio_pool.begin(), prio_pool.end(), 1);
            shuffle(key_pool.begin(), key_pool.end(), rng);
            shuffle(prio_pool.begin(), prio_pool.end(), rng);
            vector<pair<int, int>> present;
            BinarySearchTree<int> t;
            for (int i = 0; i < n && ok; i++)
            { // insert in a random order
                t.insert(key_pool[i], i, prio_pool[i]);
                present.push_back({key_pool[i], prio_pool[i]});
                ok = shape(t.root) == canonical_shape(present) && validate(t, present.size()).empty();
                checks++;
            }
            shuffle(present.begin(), present.end(), rng);
            while (present.size() > (size_t)n / 3 && ok)
            { // then remove two thirds in a random order
                t.remove(present.back().first);
                present.pop_back();
                ok = shape(t.root) == canonical_shape(present) && validate(t, present.size()).empty();
                checks++;
            }
            if (!ok)
                msg = " (trial " + to_string(trial) + ")";
        }
        check(ok, to_string(trials) + " random trees, " + to_string(checks) +
                      " inserts/removes, each matched the one valid BSH" + msg);

        // Same pairs, three different insertion orders -> the same tree.
        vector<pair<int, int>> kp;
        for (int i = 0; i < 200; i++)
            kp.push_back({i, (int)((i * 7919L) % 10007) + 1});
        BinarySearchTree<int> a, b, c;
        for (auto &p : kp)
            a.insert(p.first, 0, p.second); // sorted order
        for (auto it = kp.rbegin(); it != kp.rend(); ++it)
            b.insert(it->first, 0, it->second); // reversed
        shuffle(kp.begin(), kp.end(), rng);
        for (auto &p : kp)
            c.insert(p.first, 0, p.second); // random order
        check(shape(a.root) == shape(b.root) && shape(b.root) == shape(c.root),
              "200 pairs inserted sorted / reversed / shuffled give identical trees");
    }

    void test_against_std_map()
    {
        section("[4] 300,000 random operations vs std::map (random priorities, keys 0..399)");
        mt19937 rng(2026);
        int rounds = 100, ops = 3000;
        bool ok = true;
        string msg;
        long inserts = 0, insert_rotations = 0, removes = 0, remove_rotations = 0;
        for (int r = 0; r < rounds && ok; r++)
        {
            BinarySearchTree<string> t;
            map<int, string> ref; // reference answers
            for (int i = 0; i < ops && ok; i++)
            {
                int key = rng() % 400, op = rng() % 4;
                string v = "v" + to_string(i);
                int h_before = height(t.root);
                long rot_before = t.rotation_count;
                bool was_present = ref.count(key);
                if (op == 0)
                { // insert (only new keys; existing keys go through update)
                    if (was_present)
                        t.update(key, v);
                    else
                    {
                        t.insert(key, v);
                        inserts++;
                    }
                    ref[key] = v;
                }
                else if (op == 1)
                { // update: changes the value, or inserts if missing
                    t.update(key, v);
                    if (!was_present)
                        inserts++;
                    ref[key] = v;
                }
                else if (op == 2)
                { // remove (the key may be missing)
                    t.remove(key);
                    if (was_present)
                        removes++;
                    ref.erase(key);
                }
                else
                { // search
                    Node<string> *n = t.search(key);
                    auto it = ref.find(key);
                    if ((n == nullptr) != (it == ref.end()) || (n && n->value != it->second))
                    {
                        ok = false;
                        msg = "search(" + to_string(key) + ") gave the wrong answer";
                    }
                }
                long rotations = t.rotation_count - rot_before;
                if (op == 2)
                    remove_rotations += rotations;
                else
                    insert_rotations += rotations;
                if (rotations > 2L * max(h_before, height(t.root)))
                {
                    ok = false;
                    msg = "more than O(h) rotations";
                }
                string err = validate(t, ref.size());
                if (!err.empty())
                {
                    ok = false;
                    msg = err;
                }
            }
            vector<pair<int, string>> got;
            inorder(t.root, got);
            if (ok && got != vector<pair<int, string>>(ref.begin(), ref.end()))
            {
                ok = false;
                msg = "in-order traversal differs from std::map";
            }
        }
        check(ok, "every search matched std::map; tree valid after every single operation" +
                      (ok ? "" : ": " + msg));
        char buf[160];
        snprintf(buf, sizeof buf, "rotations per insert %.2f, per remove %.2f (theory: both < 2 on average)",
                 (double)insert_rotations / inserts, (double)remove_rotations / removes);
        check(ok && (double)insert_rotations / inserts < 2 && (double)remove_rotations / removes < 2, buf);
    }

    void test_height()
    {
        section("[5] Height when keys arrive in sorted order 1..n (a plain BST's worst case)");
        cout << "                         BSH height (min / avg / max of 5 runs)\n"
             << "        n   plain BST    p from 1..10000     p from 0..2^31-2    log2(n)\n"
             << "            (always n)\n";
        mt19937 rng(7);
        uniform_int_distribution<int> wide(0, INT_MAX - 1);
        bool ok = true;
        int tall_scaffold = 0;
        for (int n : {1000, 10000, 100000, 1000000})
        {
            int lo[2] = {INT_MAX, INT_MAX}, hi[2] = {0, 0};
            double sum[2] = {0, 0};
            for (int run = 0; run < 5; run++)
            {
                for (int v = 0; v < 2; v++)
                {
                    BinarySearchTree<int> t;
                    for (int k = 1; k <= n; k++)
                    {
                        if (v == 0)
                            t.insert(k, k); // scaffold's generator: 1..10000
                        else
                            t.insert(k, k, wide(rng)); // (almost surely) distinct priorities
                    }
                    int h = height(t.root);
                    lo[v] = min(lo[v], h);
                    hi[v] = max(hi[v], h);
                    sum[v] += h;
                }
            }
            char buf[160];
            snprintf(buf, sizeof buf, "  %7d   %9d    %4d / %5.1f / %-4d   %4d / %5.1f / %-4d    %5.1f\n",
                     n, n, lo[0], sum[0] / 5, hi[0], lo[1], sum[1] / 5, hi[1], log2((double)n));
            cout << buf;
            ok = ok && hi[1] < 4 * log2((double)n);
            tall_scaffold = hi[0];
        }
        check(ok, "distinct random priorities: height < 4 log2(n) for every n, despite sorted input");
        cout << "        note: at n = 10^6 the 1..10000 range repeats each priority ~100 times; ties\n"
             << "        are broken by insertion order, so sorted input partly returns (height "
             << tall_scaffold << ")\n";
        BinarySearchTree<int> t;
        int n = 10000;
        for (int k = 1; k <= n; k++)
            t.insert(k, k, n - k); // priorities sorted like the keys
        check(height(t.root) == n && t.rotation_count == 0,
              "if priorities happen to be sorted with the keys (p = n - k), height = n = 10000");
    }

    // Heap order and parent pointers only (BST order is checked separately), for
    // trees that contain duplicate keys.
    template <typename T>
    bool heap_and_parents_ok(Node<T> *n, Node<T> *parent)
    {
        if (!n)
            return true;
        if (n->parent != parent || (parent && n->priority > parent->priority))
            return false;
        return heap_and_parents_ok(n->left, n) && heap_and_parents_ok(n->right, n);
    }

    void test_edge_cases()
    {
        section("[6] Edge cases: duplicate keys, tied priorities, extreme keys");
        {
            BinarySearchTree<string> t;
            t.insert(5, "a", 10);
            t.insert(3, "x", 1);
            t.insert(5, "b", 20);
            vector<pair<int, string>> items;
            inorder(t.root, items);
            bool kept = items.size() == 3 && items[0].first == 3 && items[1].first == 5 &&
                        items[2].first == 5 && heap_and_parents_ok(t.root, (Node<string> *)nullptr);
            bool top = t.search(5) && t.search(5)->value == "b"; // the higher-priority copy
            t.remove(5);
            t.remove(5);
            check(kept && top && t.search(5) == nullptr && validate(t, 1).empty(),
                  "duplicate key inserted twice: both kept; two removes empty it");
        }
        {
            BinarySearchTree<int> t;
            for (int k = 1; k <= 50; k++)
                t.insert(k, k, 7);
            check(t.rotation_count == 0 && height(t.root) == 50 && validate(t, 50).empty(),
                  "50 sorted keys, all p = 7: ties never rotate -> plain-BST chain, height 50");
        }
        {
            mt19937 rng(99);
            vector<int> keys(1000);
            iota(keys.begin(), keys.end(), -500);
            shuffle(keys.begin(), keys.end(), rng);
            keys.resize(300);
            BinarySearchTree<int> t;
            bool ok = true;
            size_t n = 0;
            for (int k : keys)
            {
                t.insert(k, k, 7);
                ok = ok && validate(t, ++n).empty();
            }
            shuffle(keys.begin(), keys.end(), rng);
            for (int k : keys)
            {
                t.remove(k);
                ok = ok && validate(t, --n).empty();
            }
            check(ok && t.root == nullptr, "300 random keys, all p = 7: valid after every insert/remove");
        }
        {
            BinarySearchTree<int> t;
            int ks[] = {INT_MIN, INT_MAX, 0, -1}, ps[] = {3, 9, 5, 1};
            for (int i = 0; i < 4; i++)
                t.insert(ks[i], i, ps[i]);
            bool found = true;
            for (int k : ks)
                found = found && t.search(k) && t.search(k)->key == k;
            bool ok = found && validate(t, 4).empty();
            size_t n = 4;
            for (int k : ks)
            {
                t.remove(k);
                ok = ok && validate(t, --n).empty();
            }
            check(ok && t.root == nullptr, "INT_MIN, INT_MAX, 0, -1 as keys: insert, search, remove all work");
        }
    }

    int run_all()
    {
        cout << paint("Binary Search Heap - extended tests", "1") << "\n";
        test_worked_example();
        test_removal_cases();
        test_unique_shape();
        test_against_std_map();
        test_height();
        test_edge_cases();
        cout << "\n"
             << (failed == 0 ? paint("ALL " + to_string(passed) + " CHECKS PASSED", "1;32")
                             : paint(to_string(failed) + " CHECK(S) FAILED", "1;31"))
             << "\n";
        return failed == 0 ? 0 : 1;
    }

} // namespace bsh_test
#endif

int main(int argc, [[maybe_unused]] char **argv)
{
#ifdef BSH_TESTS
    return bsh_test::run_all();
#endif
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