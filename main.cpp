#include <iostream>
#include <string>
#include <climits>
#include <cmath>
#include <cctype>
#include <stdexcept>
#include <algorithm>
#include <sstream>
#include <vector>
#include <stack>
using namespace std;

template <typename T>
class Stack {
private:
    struct Node {
        T data;
        Node* next;
        Node(T val) : data(val), next(nullptr) {}
    };
    Node* topNode;
    Node* pgss; 

public:
    Stack() : topNode(nullptr), pgss(nullptr) {}
   
    ~Stack() {
        while (!isEmpty()) {
            pop();
        }
        pgss = nullptr;
    }
   
    Stack(const Stack& other) : topNode(nullptr), pgss(nullptr) {
        if (other.topNode) {
            vector<T> elements;
            Node* current = other.topNode;
            while (current) {
                elements.push_back(current->data);
                current = current->next;
            }
            for (auto it = elements.rbegin(); it != elements.rend(); ++it) {
                push(*it);
            }
        }
    }
   
    Stack& operator=(const Stack& other) {
        if (this != &other) {
            while (!isEmpty()) {
                pop();
            }
            if (other.topNode) {
                vector<T> elements;
                Node* current = other.topNode;
                while (current) {
                    elements.push_back(current->data);
                    current = current->next;
                }
                for (auto it = elements.rbegin(); it != elements.rend(); ++it) {
                    push(*it);
                }
            }
        }
        return *this;
    }
   
    void push(T value) {
        Node* newNode = new Node(value);
        pgss = newNode; 
        pgss->next = topNode;
        topNode = pgss;
        pgss = nullptr;
    }
   
    void pop() {
        if (isEmpty()) {
            throw underflow_error("stack underflow: cannot pop from an empty stack.");
        }
        pgss = topNode; 
        topNode = pgss->next;
        delete pgss;
        pgss = nullptr;
    }
   
    T peek() const {
        if (isEmpty()) {
            throw underflow_error("stack empty: cannot peek.");
        }
        return topNode->data;
    }
   
    bool isEmpty() const {
        return topNode == nullptr;
    }
};

class ExpressionUtils {
public:
    static int getPrecedence(char op) {
        if (op == '+' || op == '-') return 1;
        if (op == '*' || op == '/') return 2;
        if (op == '^') return 3;
        return 0;
    }
    static bool isOperator(char c) {
        return (c == '+' || c == '-' || c == '*' || c == '/' || c == '^');
    }
   
    static bool isLeftAssociative(char op) {
        return (op != '^');
    }
   
    static bool isRightAssociative(char op) {
        return (op == '^');
    }
   
    static bool areParenthesesBalanced(const string& exp) {
        Stack<char> s;
        for (char c : exp) {
            if (c == '(') {
                s.push(c);
            }
            else if (c == ')') {
                if (s.isEmpty()) return false;
                s.pop();
            }
        }
        return s.isEmpty();
    }
   
    static bool isValidNumber(const string& token) {
        if (token.empty()) return false;
       
        size_t start = 0;
        if (token[0] == '-') {
            if (token.length() == 1) return false; 
            start = 1;
        }
       
        bool hasDecimal = false;
        bool hasDigit = false;
       
        for (size_t i = start; i < token.length(); i++) {
            if (token[i] == '.') {
                if (hasDecimal) return false; 
                hasDecimal = true;
            }
            else if (isdigit(token[i])) {
                hasDigit = true;
            }
            else {
                return false; 
            }
        }
       
        return hasDigit; 
    }
};

class ExpressionManager {
private:
    vector<string> tokenize(const string& expression) {
        vector<string> tokens;
        string currentToken;
        bool expectOperand = true;
       
        for (size_t i = 0; i < expression.length(); i++) {
            char c = expression[i];
           
            if (isspace(c)) {
                if (!currentToken.empty()) {
                    tokens.push_back(currentToken);
                    currentToken.clear();
                }
                continue;
            }
           
            if (c == '-' && expectOperand) {
                if (!currentToken.empty()) {
                    tokens.push_back(currentToken);
                    currentToken.clear();
                }
                currentToken += c;
                expectOperand = true;
            }
            else if (ExpressionUtils::isOperator(c) && !expectOperand) {
                if (!currentToken.empty()) {
                    tokens.push_back(currentToken);
                    currentToken.clear();
                }
                tokens.push_back(string(1, c));
                expectOperand = true;
            }
            else if (c == '(') {
                if (!currentToken.empty()) {
                    tokens.push_back(currentToken);
                    currentToken.clear();
                }
                tokens.push_back(string(1, c));
                expectOperand = true;
            }
            else if (c == ')') {
                if (!currentToken.empty()) {
                    tokens.push_back(currentToken);
                    currentToken.clear();
                }
                tokens.push_back(string(1, c));
                expectOperand = false;
            }
            else if (isdigit(c) || c == '.') {
                currentToken += c;
                expectOperand = false;
            }
            else {
                throw invalid_argument("syntax error: invalid character '" + string(1, c) + "' in expression.");
            }
        }
       
        if (!currentToken.empty()) {
            tokens.push_back(currentToken);
        }
       
        return tokens;
    }
    double performOperation(double a, double b, char op) {
        switch (op) {
            case '+': return a + b;
            case '-': return a - b;
            case '*': return a * b;
            case '/':
                if (b == 0) {
                    throw runtime_error("math error: division by zero.");
                }
                return a / b;
            case '^': return pow(a, b);
            default:
                throw runtime_error("math error: unknown operator '" + string(1, op) + "'.");
        }
    }
public:
    string infixToPostfix(string infix) {
        if (!ExpressionUtils::areParenthesesBalanced(infix)) {
            throw invalid_argument("syntax error: mismatched parentheses.");
        }
        vector<string> tokens = tokenize(infix);
        Stack<string> s;
        string postfix = "";
       
        for (size_t i = 0; i < tokens.size(); i++) {
            string token = tokens[i];
           
            if (ExpressionUtils::isValidNumber(token)) {
                postfix += token + " ";
            }
            else if (token == "(") {
                s.push(token);
            }
            else if (token == ")") {
                while (!s.isEmpty() && s.peek() != "(") {
                    postfix += s.peek() + " ";
                    s.pop();
                }
                if (s.isEmpty()) {
                    throw invalid_argument("syntax error: missing opening parenthesis.");
                }
                s.pop(); 
            }
            else if (token.length() == 1 && ExpressionUtils::isOperator(token[0])) {
                char currentOp = token[0];
               
                while (!s.isEmpty() && s.peek() != "(") {
                    char stackOp = s.peek()[0];
                    int currentPrecedence = ExpressionUtils::getPrecedence(currentOp);
                    int stackPrecedence = ExpressionUtils::getPrecedence(stackOp);
                   
                    if (ExpressionUtils::isLeftAssociative(currentOp)) {
                        if (stackPrecedence >= currentPrecedence) {
                            postfix += s.peek() + " ";
                            s.pop();
                        } else {
                            break;
                        }
                    }
                    else {
                        if (stackPrecedence > currentPrecedence) {
                            postfix += s.peek() + " ";
                            s.pop();
                        } else {
                            break;
                        }
                    }
                }
                s.push(token);
            }
            else {
                throw invalid_argument("syntax error: invalid token '" + token + "'.");
            }
        }
       
        while (!s.isEmpty()) {
            if (s.peek() == "(") {
                throw invalid_argument("syntax error: missing closing parenthesis.");
            }
            postfix += s.peek() + " ";
            s.pop();
        }
       
        if (!postfix.empty() && postfix.back() == ' ') {
            postfix.pop_back();
        }
       
        return postfix;
    }
    string infixToPrefix(string infix) {
        if (!ExpressionUtils::areParenthesesBalanced(infix)) {
            throw invalid_argument("syntax error: mismatched parentheses.");
        }
        vector<string> tokens = tokenize(infix);
        Stack<string> st;
        vector<string> result;
       
        for (int i = tokens.size() - 1; i >= 0; --i) {
            const string& tk = tokens[i];
           
            if (ExpressionUtils::isValidNumber(tk)) {
                result.push_back(tk);
            }
            else if (tk == ")") {
                st.push(tk);
            }
            else if (tk == "(") {
                while (!st.isEmpty() && st.peek() != ")") {
                    result.push_back(st.peek());
                    st.pop();
                }
                if (st.isEmpty()) {
                    throw invalid_argument("syntax error: mismatched parentheses.");
                }
                st.pop(); 
            }
            else if (tk.length() == 1 && ExpressionUtils::isOperator(tk[0])) {
                char c = tk[0];
                while (!st.isEmpty() && ExpressionUtils::isOperator(st.peek()[0]) &&
                       (ExpressionUtils::getPrecedence(st.peek()[0]) > ExpressionUtils::getPrecedence(c) ||
                        (ExpressionUtils::getPrecedence(st.peek()[0]) == ExpressionUtils::getPrecedence(c) &&
                         ExpressionUtils::isRightAssociative(c)))) {
                    result.push_back(st.peek());
                    st.pop();
                }
                st.push(tk);
            }
            else {
                throw invalid_argument("syntax error: invalid token '" + tk + "'.");
            }
        }
       
        while (!st.isEmpty()) {
            if (st.peek() == "(" || st.peek() == ")") {
                throw invalid_argument("syntax error: mismatched parentheses.");
            }
            result.push_back(st.peek());
            st.pop();
        }
       
        reverse(result.begin(), result.end());
       
        string prefix = "";
        for (const string& t : result) {
            prefix += t + " ";
        }
        if (!prefix.empty() && prefix.back() == ' ') {
            prefix.pop_back();
        }
       
        return prefix;
    }
    double evaluatePostfix(string postfix) {
        Stack<double> s;
        stringstream ss(postfix);
        string token;
        while (ss >> token) {
            if (ExpressionUtils::isOperator(token[0]) && token.length() == 1) {
                char op = token[0];
                if (s.isEmpty()) {
                    throw runtime_error("evaluation error: insufficient operands for operator '" + string(1, op) + "'.");
                }
                double val2 = s.peek(); s.pop();
                if (s.isEmpty()) {
                    throw runtime_error("evaluation error: insufficient operands for operator '" + string(1, op) + "'.");
                }
                double val1 = s.peek(); s.pop();
                s.push(performOperation(val1, val2, op));
            } else {
                try {
                    if (!ExpressionUtils::isValidNumber(token)) {
                        throw runtime_error("evaluation error: '" + token + "' is not a valid number.");
                    }
                    double val = stod(token);
                    s.push(val);
                } catch (const exception& e) {
                    throw runtime_error("evaluation error: token '" + token + "' is not a recognizable number.");
                }
            }
        }
       
        if (s.isEmpty()) {
            throw runtime_error("evaluation error: no result.");
        }
       
        double result = s.peek();
        s.pop();
       
        if (!s.isEmpty()) {
            throw runtime_error("evaluation error: too many operands.");
        }
       
        return result;
    }
    double evaluatePrefix(string prefix) {
        Stack<double> s;
        vector<string> tokens;
        stringstream ss(prefix);
        string token;
        while (ss >> token) {
            tokens.push_back(token);
        }
        for (int i = tokens.size() - 1; i >= 0; --i) {
            const string& tk = tokens[i];
            if (ExpressionUtils::isValidNumber(tk)) {
                s.push(stod(tk));
            } else if (tk.length() == 1 && ExpressionUtils::isOperator(tk[0])) {
                if (s.isEmpty()) {
                    throw runtime_error("evaluation error: insufficient operands.");
                }
                double left = s.peek(); s.pop();
                if (s.isEmpty()) {
                    throw runtime_error("evaluation error: insufficient operands.");
                }
                double right = s.peek(); s.pop();
                double res = performOperation(left, right, tk[0]);
                s.push(res);
            } else {
                throw invalid_argument("evaluation error: invalid token '" + tk + "'.");
            }
        }
        if (s.isEmpty()) {
            throw runtime_error("evaluation error: no result.");
        }
        double result = s.peek();
        s.pop();
        if (!s.isEmpty()) {
            throw runtime_error("evaluation error: too many operands.");
        }
        return result;
    }
};

void displayMenu() {
    cout << "\n============================================\n";
    cout << " ds project 2: stack calculator \n";
    cout << "============================================\n";
    cout << "1. set infix expression\n";
    cout << "2. convert to postfix\n";
    cout << "3. convert to prefix\n";
    cout << "4. evaluate using postfix\n";
    cout << "5. evaluate using prefix\n";
    cout << "6. help / instructions\n";
    cout << "0. exit\n";
    cout << "============================================\n";
    cout << "select an option: ";
}
void clearScreen() {
    #ifdef _WIN32
        system("cls");
    #else
        system("clear");
    #endif
}
void displayExamples() {
    cout << "\n--- examples of supported expressions ---\n";
    cout << "* simple: 3 + 4 * 2\n";
    cout << "* left associativity: 10 / 2 / 5 = 1 (not 10)\n";
    cout << "* negative: -5 + 3\n";
    cout << "* float: 3.14 * 2.5\n";
    cout << "* negative float: -2.5 + 1.3\n";
    cout << "* parentheses: (3 + 4) * 2\n";
    cout << "* complex: -3.5 * (2 + -4.2) / 1.5\n";
    cout << "* exponent: 2 ^ 3 ^ 2 = 512 (right-associative)\n";
    cout << "* multiple same precedence: 8 / 4 * 2 = 4 (left to right)\n";
}
void displayAssociativityRules() {
    cout << "\n--- operator associativity rules ---\n";
    cout << "* left-associative (evaluate left to right): +, -, *, /\n";
    cout << " Example: 10 / 2 / 5 = (10 / 2) / 5 = 5 / 5 = 1\n";
    cout << "* right-associative (evaluate right to left): ^\n";
    cout << " Example: 2 ^ 3 ^ 2 = 2 ^ (3 ^ 2) = 2 ^ 9 = 512\n";
}
int main() {
    ExpressionManager manager;
    string currentInfix = "";
    string currentPostfix = "";
    string currentPrefix = "";
    int choice;
    do {
        displayMenu();
        if (!(cin >> choice)) {
            cin.clear();
            cin.ignore(INT_MAX, '\n');
            cout << "invalid input. please enter a number.\n";
            continue;
        }
        cin.ignore();
        try {
            switch (choice) {
                case 1: {
                    cout << "\nenter infix expression (e.g., -3.5 + 4 * (-2)): ";
                    getline(cin, currentInfix);
                    if (currentInfix.empty()) {
                        cout << "error: expression cannot be empty.\n";
                    } else {
                        cout << "expression stored successfully.\n";
                        currentPostfix = "";
                        currentPrefix = "";
                    }
                    break;
                }
                case 2: {
                    if (currentInfix.empty()) {
                        cout << "error: no expression set. please use option 1 first.\n";
                    } else {
                        currentPostfix = manager.infixToPostfix(currentInfix);
                        cout << "\n>>> postfix result: " << currentPostfix << "\n";
                    }
                    break;
                }
                case 3: {
                    if (currentInfix.empty()) {
                        cout << "error: no expression set. please use option 1 first.\n";
                    } else {
                        currentPrefix = manager.infixToPrefix(currentInfix);
                        cout << "\n>>> prefix result: " << currentPrefix << "\n";
                    }
                    break;
                }
                case 4: {
                    if (currentInfix.empty()) {
                        cout << "error: no expression set. please use option 1 first.\n";
                    } else {
                        cout << "\nperforming evaluation using postfix...\n";
                        if (currentPostfix.empty()) {
                            currentPostfix = manager.infixToPostfix(currentInfix);
                        }
                        cout << "postfix: " << currentPostfix << "\n";
                        double result = manager.evaluatePostfix(currentPostfix);
                        cout << ">>> calculation result: " << result << "\n";
                    }
                    break;
                }
                case 5: {
                    if (currentInfix.empty()) {
                        cout << "error: no expression set. please use option 1 first.\n";
                    } else {
                        cout << "\nperforming evaluation using prefix...\n";
                        if (currentPrefix.empty()) {
                            currentPrefix = manager.infixToPrefix(currentInfix);
                        }
                        cout << "prefix: " << currentPrefix << "\n";
                        double result = manager.evaluatePrefix(currentPrefix);
                        cout << ">>> calculation result: " << result << "\n";
                    }
                    break;
                }
                case 6: {
                    cout << "\n--- instructions ---\n";
                    cout << "* supports: multi-digit numbers, floating-point, negative numbers\n";
                    cout << "* operators: +, -, *, /, ^ (exponentiation)\n";
                    cout << "* use parentheses for grouping: (a + b) * c\n";
                    cout << "* negative numbers: -3.5, -2, etc.\n";
                    cout << "* spaces are optional but recommended for readability\n";
                    displayAssociativityRules();
                    cout << "\n";
                    displayExamples();
                    break;
                }
                case 0:
                    cout << "exiting program. goodbye!\n";
                    break;
                default:
                    cout << "invalid option. please try again.\n";
            }
        } catch (const exception& e) {
            cout << "\n[!] error: " << e.what() << "\n";
        }
        if (choice != 0) {
            cout << "\npress enter to continue...";
            cin.get();
            clearScreen();
        }
    } while (choice != 0);
    return 0;
}