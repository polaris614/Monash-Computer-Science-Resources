#include <iostream>
#include <string>

#include "hash_table.h"

using namespace std;

// Record of the followers of one user
struct FollowersRecord
{
    // The number of followers this record represents
    int n = 0;
    // The string array of those followers' usernames
    string *followers = nullptr;

    string serialise()
    {
        string result = "";
        for (int i = 0; i < n; i++)
        {
            result += followers[i];
            if (i != n - 1)
            {
                result += "-";
            }
        }
        return result;
    }

    void deserialise(string record)
    {
        // Get rid of existing array on the heap first
        if (followers != nullptr)
        {
            delete[] followers;
            followers = nullptr;
        }

        if (record.empty())
        {
            n = 0;
            return;
        }

        // Count how many usernames are in the string
        int count = 1;
        for (int i = 0; i < record.length(); i++)
        {
            if (record[i] == '-')
            {
                count++;
            }
        }

        n = count;
        followers = new string[n];

        int index = 0;
        string current = "";
        for (int i = 0; i < record.length(); i++)
        {
            if (record[i] == '-')
            {
                followers[index] = current;
                index++;
                current = "";
            }
            else
            {
                current += record[i];
            }
        }
        // Store the last accumulated username
        followers[index] = current;
    }
};

struct FollowersDatabase
{
    HashTable ht;

    // Loads the FollowersRecord for a given username or an empty one if the user doesn't have an entry in the hash table
    FollowersRecord load(string username)
    {
        FollowersRecord record;
        try
        {
            string serialised = ht.search(username);
            record.deserialise(serialised);
        }
        catch (const string &error)
        {
        }
        return record;
    }

    void add_follower(string username, string follower)
    {
        FollowersRecord record = load(username);

        // Check if this follower is already following the user
        for (int i = 0; i < record.n; i++)
        {
            if (record.followers[i] == follower)
            {
                return;
            }
        }

        // Build a new array with the extra follower appended
        string *updated = new string[record.n + 1];
        for (int i = 0; i < record.n; i++)
        {
            updated[i] = record.followers[i];
        }
        updated[record.n] = follower;

        if (record.followers != nullptr)
        {
            delete[] record.followers;
        }
        record.followers = updated;
        record.n = record.n + 1;

        ht.insert(username, record.serialise());
    }

    void delete_follower(string username, string follower)
    {
        FollowersRecord record = load(username);

        int found_index = -1;
        for (int i = 0; i < record.n; i++)
        {
            if (record.followers[i] == follower)
            {
                found_index = i;
                break;
            }
        }

        if (found_index == -1)
        {
            return;
        }

        string *updated = new string[record.n - 1];
        int index = 0;
        for (int i = 0; i < record.n; i++)
        {
            if (i != found_index)
            {
                updated[index] = record.followers[i];
                index++;
            }
        }

        if (record.followers != nullptr)
        {
            delete[] record.followers;
        }
        record.followers = updated;
        record.n = record.n - 1;

        ht.insert(username, record.serialise());
    }

    void print_followers(string username)
    {
        FollowersRecord record = load(username);

        if (record.n == 0)
        {
            cout << "User does not have any followers" << endl;
            return;
        }

        for (int i = 0; i < record.n; i++)
        {
            cout << record.followers[i] << endl;
        }
    }
};

int ontrack_tests()
{
    FollowersDatabase db;

    string menu = "1. Add new follower for a user\n2. Remove a follower from a user\n3. Print all followers of a user\n4. See the menu\n5. Quit";

    cout << menu << endl;
    int command = 0;
    cout << "Enter command (1-5):" << endl;
    cin >> command;

    while (command != 5)
    {
        // The hash table methods throw when they are empty / non existant, so we wrap
        // each action in a try/catch and report the error instead of crashing.
        try
        {
            if (command == 1)
            {
                cout << "Enter the username of the user who was followed:" << endl;
                string username;
                cin >> username;

                cout << "Enter the username of the follower:" << endl;
                string follower;
                cin >> follower;

                db.add_follower(username, follower);
            }
            else if (command == 2)
            {
                cout << "Enter the username of the user who was unfollowed:" << endl;
                string username;
                cin >> username;

                cout << "Enter the username of the unfollower:" << endl;
                string unfollower;
                cin >> unfollower;

                db.delete_follower(username, unfollower);
            }
            else if (command == 3)
            {
                cout << "Enter a username to see their followers:" << endl;
                string username;
                cin >> username;

                db.print_followers(username);
            }
            else if (command == 4)
            {
                cout << menu << endl;
            }
            else
            {
                cout << "Unknown command." << endl;
            }
        }
        catch (const string error)
        {
            cout << "Error: " << error << endl;
        }

        cout << "Enter command (1-5):" << endl;
        cin >> command;
        if (!cin)
        {
            cerr << "ERROR: Could not read next command" << endl;
            return 1;
        }
    }
    return 0;
}

int main(int argc, char **argv)
{
    if (argc == 2)
    {
        return ontrack_tests();
    }
    return 0;
}