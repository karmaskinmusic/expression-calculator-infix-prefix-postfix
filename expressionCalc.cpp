#include <iostream>
#include <stack>
#include <vector>
#include <string>
#include <stdexcept>
#include <cctype>
#include <sstream>
#include <cmath>
#include <algorithm>

using namespace std;

enum class TokenType
{
    Number,
    Operator,
    LeftParen,
    RightParen
};

struct Token
{
    TokenType type;
    string value;
};

bool isOperatorChar(char c)
{
    return c == '+' || c == '-' || c == '*' || c == '/' || c == '^';
}

bool isRightAssociative(char op)
{
    return op == '^';
}

int precedence(char op)
{
    switch (op)
    {
    case '^': return 3;
    case '*':
    case '/': return 2;
    case '+':
    case '-': return 1;
    default:  return 0;
    }
}

bool isNumericToken(const string& s)
{
    if (s.empty()) return false;

    size_t start = 0;
    if (s[0] == '-') start = 1;

    if (start == s.size()) return false;

    for (size_t i = start; i < s.size(); i++)
    {
        if (!isdigit(static_cast<unsigned char>(s[i])))
            return false;
    }

    return true;
}

// ------------------------------------
// TOKENIZER
// Supports:
//   - integers
//   - spaces
//   - unary negative numbers like: -5, (-3), 4 * -2
// ------------------------------------
vector<Token> tokenize(const string& expr)
{
    vector<Token> tokens;
    size_t i = 0;

    while (i < expr.size())
    {
        char c = expr[i];

        if (isspace(static_cast<unsigned char>(c)))
        {
            i++;
            continue;
        }

        if (c == '(')
        {
            tokens.push_back({TokenType::LeftParen, "("});
            i++;
            continue;
        }

        if (c == ')')
        {
            tokens.push_back({TokenType::RightParen, ")"});
            i++;
            continue;
        }

        // Handle numbers, including unary negative
        if (isdigit(static_cast<unsigned char>(c)) ||
            (c == '-' &&
             (
                tokens.empty() ||
                tokens.back().type == TokenType::Operator ||
                tokens.back().type == TokenType::LeftParen
             )))
        {
            size_t start = i;

            // consume unary minus if present
            if (expr[i] == '-')
                i++;

            if (i >= expr.size() || !isdigit(static_cast<unsigned char>(expr[i])))
            {
                throw runtime_error("Invalid use of unary minus.");
            }

            while (i < expr.size() && isdigit(static_cast<unsigned char>(expr[i])))
            {
                i++;
            }

            tokens.push_back({TokenType::Number, expr.substr(start, i - start)});
            continue;
        }

        if (isOperatorChar(c))
        {
            tokens.push_back({TokenType::Operator, string(1, c)});
            i++;
            continue;
        }

        throw runtime_error(string("Invalid character in expression: ") + c);
    }

    return tokens;
}

// Join tokens with spaces for readable output
string tokensToString(const vector<Token>& tokens)
{
    ostringstream out;
    for (size_t i = 0; i < tokens.size(); i++)
    {
        out << tokens[i].value;
        if (i + 1 < tokens.size())
            out << ' ';
    }
    return out.str();
}

// ------------------------------------
// INFIX -> POSTFIX (Shunting Yard)
// ------------------------------------
vector<Token> infixToPostfix(const vector<Token>& infix)
{
    vector<Token> output;
    stack<Token> ops;

    for (const Token& token : infix)
    {
        if (token.type == TokenType::Number)
        {
            output.push_back(token);
        }
        else if (token.type == TokenType::Operator)
        {
            char currentOp = token.value[0];

            while (!ops.empty() && ops.top().type == TokenType::Operator)
            {
                char topOp = ops.top().value[0];

                bool shouldPop =
                    (!isRightAssociative(currentOp) && precedence(currentOp) <= precedence(topOp)) ||
                    ( isRightAssociative(currentOp) && precedence(currentOp) <  precedence(topOp));

                if (!shouldPop)
                    break;

                output.push_back(ops.top());
                ops.pop();
            }

            ops.push(token);
        }
        else if (token.type == TokenType::LeftParen)
        {
            ops.push(token);
        }
        else if (token.type == TokenType::RightParen)
        {
            bool foundLeftParen = false;

            while (!ops.empty())
            {
                if (ops.top().type == TokenType::LeftParen)
                {
                    foundLeftParen = true;
                    ops.pop();
                    break;
                }

                output.push_back(ops.top());
                ops.pop();
            }

            if (!foundLeftParen)
                throw runtime_error("Mismatched parentheses.");
        }
    }

    while (!ops.empty())
    {
        if (ops.top().type == TokenType::LeftParen || ops.top().type == TokenType::RightParen)
            throw runtime_error("Mismatched parentheses.");

        output.push_back(ops.top());
        ops.pop();
    }

    return output;
}

// ------------------------------------
// INFIX -> PREFIX
// Reverse tokens, swap parentheses,
// convert to postfix, reverse result.
// ------------------------------------
vector<Token> infixToPrefix(const vector<Token>& infix)
{
    vector<Token> reversed = infix;
    reverse(reversed.begin(), reversed.end());

    for (Token& token : reversed)
    {
        if (token.type == TokenType::LeftParen)
        {
            token.type = TokenType::RightParen;
            token.value = ")";
        }
        else if (token.type == TokenType::RightParen)
        {
            token.type = TokenType::LeftParen;
            token.value = "(";
        }
    }

    vector<Token> postfix = infixToPostfix(reversed);
    reverse(postfix.begin(), postfix.end());
    return postfix;
}

// ------------------------------------
// POSTFIX EVALUATION
// Numeric expressions only
// ------------------------------------
long long applyOperator(long long left, long long right, char op)
{
    switch (op)
    {
    case '+': return left + right;
    case '-': return left - right;
    case '*': return left * right;
    case '/':
        if (right == 0)
            throw runtime_error("Division by zero.");
        return left / right;
    case '^':
        if (right < 0)
            throw runtime_error("Negative exponents are not supported in integer evaluation.");
        return static_cast<long long>(pow(left, right));
    default:
        throw runtime_error("Unknown operator.");
    }
}

long long evaluatePostfix(const vector<Token>& postfix)
{
    stack<long long> st;

    for (const Token& token : postfix)
    {
        if (token.type == TokenType::Number)
        {
            st.push(stoll(token.value));
        }
        else if (token.type == TokenType::Operator)
        {
            if (st.size() < 2)
                throw runtime_error("Invalid postfix expression.");

            long long right = st.top(); st.pop();
            long long left  = st.top(); st.pop();

            long long result = applyOperator(left, right, token.value[0]);
            st.push(result);
        }
        else
        {
            throw runtime_error("Invalid token in postfix evaluation.");
        }
    }

    if (st.size() != 1)
        throw runtime_error("Invalid postfix expression.");

    return st.top();
}

void printMenu()
{
    cout << "\n============================================\n";
    cout << " INFIX -> POSTFIX / PREFIX CALCULATOR\n";
    cout << "============================================\n";
    cout << "1. Convert infix to postfix\n";
    cout << "2. Convert infix to prefix\n";
    cout << "3. Convert + evaluate\n";
    cout << "4. Exit\n";
    cout << "Choice: ";
}

int main()
{
    while (true)
    {
        try
        {
            printMenu();

            int choice;
            cin >> choice;
            cin.ignore(numeric_limits<streamsize>::max(), '\n');

            if (choice == 4)
            {
                cout << "Goodbye.\n";
                break;
            }

            if (choice < 1 || choice > 4)
            {
                cout << "Invalid choice.\n";
                continue;
            }

            cout << "Enter infix expression: ";
            string expression;
            getline(cin, expression);

            vector<Token> infix = tokenize(expression);

            if (choice == 1)
            {
                vector<Token> postfix = infixToPostfix(infix);
                cout << "Postfix: " << tokensToString(postfix) << '\n';
            }
            else if (choice == 2)
            {
                vector<Token> prefix = infixToPrefix(infix);
                cout << "Prefix: " << tokensToString(prefix) << '\n';
            }
            else if (choice == 3)
            {
                vector<Token> postfix = infixToPostfix(infix);
                vector<Token> prefix = infixToPrefix(infix);

                cout << "Postfix: " << tokensToString(postfix) << '\n';
                cout << "Prefix : " << tokensToString(prefix) << '\n';
                cout << "Result : " << evaluatePostfix(postfix) << '\n';
            }
        }
        catch (const exception& e)
        {
            cout << "Error: " << e.what() << '\n';
        }
    }

    return 0;
}
