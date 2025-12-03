#include <iostream>
#include <cmath>
#include <string>
#include <iomanip>
#include <functional>
#include <limits>

using namespace std;

// ==========================================
// Function Parser (Simple expression evaluator)
// ==========================================
class FunctionParser {
private:
    string expr;
    double x_value;

    // Simple recursive descent parser for basic math expressions
    double parse(const string& s, size_t& pos);
    double parseTerm(const string& s, size_t& pos);
    double parseFactor(const string& s, size_t& pos);
    double parseNumber(const string& s, size_t& pos);
    void skipSpaces(const string& s, size_t& pos);

public:
    FunctionParser(const string& expression) : expr(expression), x_value(0) {}
    
    double evaluate(double x) {
        x_value = x;
        size_t pos = 0;
        return parse(expr, pos);
    }
};

void FunctionParser::skipSpaces(const string& s, size_t& pos) {
    while (pos < s.length() && isspace(s[pos])) pos++;
}

double FunctionParser::parseNumber(const string& s, size_t& pos) {
    skipSpaces(s, pos);
    
    if (s[pos] == 'x') {
        pos++;
        return x_value;
    }
    
    size_t start = pos;
    if (s[pos] == '-' || s[pos] == '+') pos++;
    while (pos < s.length() && (isdigit(s[pos]) || s[pos] == '.')) pos++;
    
    return stod(s.substr(start, pos - start));
}

double FunctionParser::parseFactor(const string& s, size_t& pos) {
    skipSpaces(s, pos);
    
    // Handle functions like sin, cos, sqrt
    if (pos < s.length() && isalpha(s[pos])) {
        string func;
        size_t start = pos;
        while (pos < s.length() && isalpha(s[pos])) pos++;
        func = s.substr(start, pos - start);
        
        if (func == "x") {
            return x_value;
        }
        
        skipSpaces(s, pos);
        if (pos < s.length() && s[pos] == '(') {
            pos++;
            double arg = parse(s, pos);
            skipSpaces(s, pos);
            if (pos < s.length() && s[pos] == ')') pos++;
            
            if (func == "sin") return sin(arg);
            if (func == "cos") return cos(arg);
            if (func == "tan") return tan(arg);
            if (func == "sqrt") return sqrt(arg);
            if (func == "exp") return exp(arg);
            if (func == "log") return log(arg);
        }
    }
    
    if (s[pos] == '(') {
        pos++;
        double result = parse(s, pos);
        skipSpaces(s, pos);
        if (pos < s.length() && s[pos] == ')') pos++;
        return result;
    }
    
    if (s[pos] == '-') {
        pos++;
        return -parseFactor(s, pos);
    }
    
    return parseNumber(s, pos);
}

double FunctionParser::parseTerm(const string& s, size_t& pos) {
    double result = parseFactor(s, pos);
    
    skipSpaces(s, pos);
    while (pos < s.length()) {
        char op = s[pos];
        
        if (op == '*') {
            pos++;
            result *= parseFactor(s, pos);
        } else if (op == '/') {
            pos++;
            result /= parseFactor(s, pos);
        } else if (op == '^') {
            pos++;
            result = pow(result, parseFactor(s, pos));
        } else {
            break;
        }
        skipSpaces(s, pos);
    }
    
    return result;
}

double FunctionParser::parse(const string& s, size_t& pos) {
    double result = parseTerm(s, pos);
    
    skipSpaces(s, pos);
    while (pos < s.length()) {
        char op = s[pos];
        
        if (op == '+') {
            pos++;
            result += parseTerm(s, pos);
        } else if (op == '-') {
            pos++;
            result -= parseTerm(s, pos);
        } else {
            break;
        }
        skipSpaces(s, pos);
    }
    
    return result;
}

// ==========================================
// Derivative using numerical differentiation
// ==========================================
double derivative(function<double(double)> f, double x) {
    double h = 1e-6;
    return (f(x + h) - f(x - h)) / (2.0 * h);
}

// ==========================================
// Bisection Method
// ==========================================
void bisection(function<double(double)> f, double a, double b, double tol) {
    cout << "\n--- Bisection Method ---\n";
    
    if (f(a) * f(b) > 0) {
        cout << "Invalid interval! f(a) and f(b) must have opposite signs.\n";
        return;
    }
    
    cout << left << setw(6) << "Iter" << setw(10) << "a" << setw(10) << "b" 
         << setw(10) << "c" << setw(10) << "f(c)" << endl;
    
    int iter_count = 1;
    double c;
    
    while (abs(b - a) > tol) {
        c = (a + b) / 2.0;
        cout << left << setw(6) << iter_count 
             << setw(10) << fixed << setprecision(6) << a
             << setw(10) << b << setw(10) << c << setw(10) << f(c) << endl;
        
        if (f(c) == 0) {
            break;
        } else if (f(a) * f(c) < 0) {
            b = c;
        } else {
            a = c;
        }
        iter_count++;
    }
    
    cout << "\nApproximate Root: " << fixed << setprecision(6) << c << "\n\n";
}

// ==========================================
// Newton-Raphson Method
// ==========================================
void newton_raphson(function<double(double)> f, double x0, double tol, int max_iter = 20) {
    cout << "\n--- Newton-Raphson Method ---\n";
    cout << left << setw(6) << "Iter" << setw(12) << "x_n" << setw(12) << "f(x_n)" 
         << setw(12) << "f'(x_n)" << setw(12) << "x_(n+1)" << endl;
    
    for (int i = 1; i <= max_iter; i++) {
        double fx = f(x0);
        double fpx = derivative(f, x0);
        
        if (fpx == 0) {
            cout << "Zero derivative! Cannot continue.\n";
            return;
        }
        
        double x1 = x0 - fx / fpx;
        
        cout << left << setw(6) << i 
             << setw(12) << fixed << setprecision(6) << x0
             << setw(12) << fx << setw(12) << fpx << setw(12) << x1 << endl;
        
        if (abs(x1 - x0) < tol) {
            cout << "\nApproximate Root: " << fixed << setprecision(6) << x1 << "\n\n";
            return;
        }
        
        x0 = x1;
    }
    
    cout << "\nDid not converge within the maximum number of iterations.\n\n";
}

// ==========================================
// Successive Approximation (Fixed Point)
// ==========================================
void successive_approx(function<double(double)> g, double x0, double tol, int max_iter = 20) {
    cout << "\n--- Successive Approximation Method ---\n";
    cout << left << setw(6) << "Iter" << setw(12) << "x_n" 
         << setw(12) << "x_(n+1)" << setw(12) << "Error" << endl;
    
    for (int i = 1; i <= max_iter; i++) {
        double x1 = g(x0);
        double error = abs(x1 - x0);
        
        cout << left << setw(6) << i 
             << setw(12) << fixed << setprecision(6) << x0
             << setw(12) << x1 << setw(12) << error << endl;
        
        if (error < tol) {
            cout << "\nApproximate Root: " << fixed << setprecision(6) << x1 << "\n\n";
            return;
        }
        
        x0 = x1;
    }
    
    cout << "\nDid not converge within the maximum number of iterations.\n\n";
}

// ==========================================
// Main Menu
// ==========================================
int main() {
    while (true) {
        cout << "\n========== NUMERICAL METHODS SOLVER ==========\n";
        cout << "1. Bisection Method\n";
        cout << "2. Newton-Raphson Method\n";
        cout << "3. Successive Approximation Method\n";
        cout << "4. Quit Program\n";
        
        int choice;
        cout << "Enter your choice (1-4): ";
        cin >> choice;
        
        if (choice == 4) {
            cout << "\nExiting program... Goodbye!\n\n";
            break;
        }
        
        string equation;
        cout << "Enter the function f(x), e.g x^3 - 4*x + 1: ";
        cin.ignore();
        getline(cin, equation);
        
        FunctionParser parser(equation);
        function<double(double)> f = [&parser](double x) { return parser.evaluate(x); };
        
        if (choice == 1) {
            double a, b, tol;
            cout << "Enter a: ";
            cin >> a;
            cout << "Enter b: ";
            cin >> b;
            cout << "Enter tolerance (e.g., 0.001): ";
            cin >> tol;
            bisection(f, a, b, tol);
            
        } else if (choice == 2) {
            double x0, tol;
            cout << "Enter initial guess x0: ";
            cin >> x0;
            cout << "Enter tolerance: ";
            cin >> tol;
            newton_raphson(f, x0, tol);
            
        } else if (choice == 3) {
            string g_equation;
            cout << "Enter g(x) for fixed point (example: (x^3 + 1)/5 ): ";
            cout << "g(x) = ";
            cin.ignore();
            getline(cin, g_equation);
            
            FunctionParser g_parser(g_equation);
            function<double(double)> g = [&g_parser](double x) { return g_parser.evaluate(x); };
            
            double x0, tol;
            cout << "Enter initial guess x0: ";
            cin >> x0;
            cout << "Enter tolerance: ";
            cin >> tol;
            successive_approx(g, x0, tol);
            
        } else {
            cout << "Invalid choice! Try again.\n\n";
        }
    }
    
    return 0;
}