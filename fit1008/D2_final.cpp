#include <iostream>
#include <string>
#include <vector>

using namespace std;

struct ContactBook;
struct ContactBookNode;

// You may assume that the User->nickname always matches the nickname it is inserted under.
struct User
{
    string nickname;
    string display_name;
    int user_score;
};

struct ContactBookNode
{
    string nickname;
    User *associated_user;
    // This will remain a nullptr if we don't see a collision.
    ContactBook *recursed_book = nullptr;

    // Define this after the ContactBook struct is defined.
    ~ContactBookNode();
};

struct ContactBook
{
    const int table_size = 27;
    // Depth determines how the hash table functions
    int depth = 0;
    int size = 0;
    // table is value-initialized () so every slot starts as nullptr
    ContactBookNode **table = new ContactBookNode *[table_size]();

    ContactBook() : ContactBook(0) {}
    ContactBook(int start_depth) : depth(start_depth) {}
    ~ContactBook()
    {
        for (int i = 0; i < table_size; i++)
        {
            delete table[i];
        }
        delete[] table;
    }

    int hash(const string &nickname)
    {
        // Use the depth parameter!
        // Characters beyond the nickname's length hash to the final empty slot
        if (depth >= (int)nickname.length())
        {
            return table_size - 1;
        }
        return nickname[depth] - 'a';
    }

    void insert_user(const string &nickname, User *user_data)
    {
        int h = hash(nickname);

        if (table[h] == nullptr)
        {
            // Free slot = place the new contact directly.
            table[h] = new ContactBookNode();
            table[h]->nickname = nickname;
            table[h]->associated_user = user_data;
            table[h]->recursed_book = nullptr;
            size++;
            return;
        }

        if (table[h]->recursed_book != nullptr)
        {
            // There is already a subtable here so recurse into it
            ContactBook *child = table[h]->recursed_book;
            int size_before = child->size;
            child->insert_user(nickname, user_data);
            size += child->size - size_before;
            return;
        }

        if (table[h]->nickname == nickname)
        {
            // Same nickname, so just point it at the new user. Splitting two identical
            // nicknames would recurse forever, since they never hash to different slots.
            table[h]->associated_user = user_data;
            return;
        }

        // Collision with an existing leaf, split it into a deeper ContactBook
        ContactBook *new_book = new ContactBook(depth + 1);
        new_book->insert_user(table[h]->nickname, table[h]->associated_user);
        new_book->insert_user(nickname, user_data);

        table[h]->nickname = "";
        table[h]->associated_user = nullptr;
        table[h]->recursed_book = new_book;
        size++;
    }

    User *retrieve_user(const string &nickname)
    {
        int h = hash(nickname);
        if (table[h] == nullptr)
        {
            return nullptr;
        }
        if (table[h]->recursed_book != nullptr)
        {
            return table[h]->recursed_book->retrieve_user(nickname);
        }
        if (table[h]->nickname == nickname)
        {
            return table[h]->associated_user;
        }
        return nullptr;
    }

    // Only used or valid to call once size == 1 to return the single remaining user
    User *find_single_user()
    {
        for (int i = 0; i < table_size; i++)
        {
            if (table[i] != nullptr)
            {
                if (table[i]->recursed_book != nullptr)
                {
                    return table[i]->recursed_book->find_single_user();
                }
                return table[i]->associated_user;
            }
        }
        return nullptr;
    }

    void delete_user(const string &nickname)
    {
        int h = hash(nickname);
        if (table[h] == nullptr)
        {
            return;
        }

        if (table[h]->recursed_book != nullptr)
        {
            ContactBook *child = table[h]->recursed_book;
            int size_before = child->size;
            child->delete_user(nickname);
            if (child->size == size_before)
            {
                return; // the nickname was not in there, so nothing changed
            }
            size--;

            if (child->size == 1)
            {
                // No collision left to justify the subtable, so collapse it back into a single leaf node
                User *remaining_user = child->find_single_user();
                string remaining_nickname = remaining_user->nickname;

                delete table[h];

                table[h] = new ContactBookNode();
                table[h]->nickname = remaining_nickname;
                table[h]->associated_user = remaining_user;
                table[h]->recursed_book = nullptr;
            }
            return;
        }

        if (table[h]->nickname == nickname)
        {
            delete table[h];
            table[h] = nullptr;
            size--;
        }
    }

    bool search(const string &nickname)
    {
        // Every entry reacable from this point already shares the same prefix consisting of the characters matched so to get here
        if ((int)nickname.length() <= depth)
        {
            return size > 0;
        }

        int h = hash(nickname);
        if (table[h] == nullptr)
        {
            return false;
        }
        if (table[h]->recursed_book != nullptr)
        {
            return table[h]->recursed_book->search(nickname);
        }

        const string &candidate = table[h]->nickname;
        if (candidate.length() < nickname.length())
        {
            return false;
        }
        return candidate.compare(0, nickname.length(), nickname) == 0;
    }
};

ContactBookNode::~ContactBookNode()
{
    // This needs to be defined after the ContactBook definition.
    delete recursed_book;
}

// Nicknames are only allowed to contain the lowercase characters a-z, so anything
// else would send hash() outside the bounds of the table. main() checks this before
// it hands anything to the ContactBook.
bool valid_nickname(const string &nickname)
{
    if (nickname.empty())
    {
        return false;
    }
    for (int i = 0; i < (int)nickname.length(); i++)
    {
        if (nickname[i] < 'a' || nickname[i] > 'z')
        {
            return false;
        }
    }
    return true;
}

int main()
{
    ContactBook book;

    // The ContactBook only ever borrows a User*: insert_user stores the pointer, and
    // delete_user frees its own node but never the User behind it. So main() owns every
    // User it allocates, and is responsible for deleting them again.
    vector<User *> users;

    string menu = "1. Add a contact\n2. Retrieve a contact\n3. Remove a contact\n4. Search by prefix\n5. Show the number of contacts\n6. See the menu again\n7. Quit";
    int command = 6;
    while (command != 7)
    {
        if (command == 1)
        {
            cout << "Enter the nickname:" << endl;
            string nickname;
            cin >> nickname;

            if (!valid_nickname(nickname))
            {
                cout << "Nicknames must use the lowercase letters a-z only" << endl;
            }
            else if (book.retrieve_user(nickname) != nullptr)
            {
                // Checked here so that insert_user is only ever called on a nickname
                // we know is free, and never has to throw.
                cout << "The nickname '" << nickname << "' is already taken" << endl;
            }
            else
            {
                cout << "Enter the display name:" << endl;
                string display_name;
                cin >> display_name;

                cout << "Enter the user score:" << endl;
                int user_score;
                cin >> user_score;

                User *user = new User;
                user->nickname = nickname;
                user->display_name = display_name;
                user->user_score = user_score;

                book.insert_user(nickname, user);
                users.push_back(user); // main() keeps hold of it so it can free it later
                cout << "Added " << display_name << " under the nickname '" << nickname << "'" << endl;
            }
        }
        else if (command == 2)
        {
            cout << "Enter the nickname to retrieve:" << endl;
            string nickname;
            cin >> nickname;

            if (!valid_nickname(nickname))
            {
                cout << "Nicknames must use the lowercase letters a-z only" << endl;
            }
            else
            {
                User *user = book.retrieve_user(nickname);
                if (user == nullptr)
                {
                    cout << "No contact is saved under '" << nickname << "'" << endl;
                }
                else
                {
                    cout << "Nickname: " << user->nickname
                         << " | Display name: " << user->display_name
                         << " | Score: " << user->user_score << endl;
                }
            }
        }
        else if (command == 3)
        {
            cout << "Enter the nickname to remove:" << endl;
            string nickname;
            cin >> nickname;

            User *user = valid_nickname(nickname) ? book.retrieve_user(nickname) : nullptr;
            if (user == nullptr)
            {
                // Checked here so that delete_user is only ever called on a nickname
                // we know is present, and never has to throw.
                cout << "No contact is saved under '" << nickname << "'" << endl;
            }
            else
            {
                book.delete_user(nickname);

                // The book has dropped its node, so now main() frees the User itself.
                for (int i = 0; i < (int)users.size(); i++)
                {
                    if (users[i] == user)
                    {
                        users.erase(users.begin() + i);
                        break;
                    }
                }
                delete user;
                cout << "Removed the contact '" << nickname << "'" << endl;
            }
        }
        else if (command == 4)
        {
            cout << "Enter the prefix to search for:" << endl;
            string prefix;
            cin >> prefix;

            if (!valid_nickname(prefix))
            {
                cout << "Prefixes must use the lowercase letters a-z only" << endl;
            }
            else if (book.search(prefix))
            {
                cout << "Yes - at least one contact has the prefix '" << prefix << "'" << endl;
            }
            else
            {
                cout << "No contact has the prefix '" << prefix << "'" << endl;
            }
        }
        else if (command == 5)
        {
            cout << "The contact book holds " << book.size << " contact(s)" << endl;
        }
        else if (command == 6)
        {
            cout << menu << endl;
        }

        cout << "Enter command (1-7):" << endl;
        if (!(cin >> command))
        {
            // End of input, or something that isn't a number - stop rather than loop forever.
            break;
        }
    }

    // Everything main() allocated, main() cleans up.
    for (int i = 0; i < (int)users.size(); i++)
    {
        delete users[i];
    }
    users.clear();

    return 0;
}