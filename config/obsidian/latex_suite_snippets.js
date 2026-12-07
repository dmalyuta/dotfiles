export default [
    // Math mode
    // ${}$0{}$ or ${} $0 {}$ is recommended over $$0$ as this avoids the flickering when typing spaces
    // and also avoids a lag issues when on an empty line and everything below is suddenly display math for a short second.
    { trigger: "mk", replacement: "${}$0{}$", options: "tA" },
    { trigger: "mk", replacement: "\\($0\\)", options: "TA" },
    {
        // this is a very complex snippet to make sure the `$$` are on an empty line but no unnecessary newline is added.
        // as `$$` behave like codeblocks in reading mode even though the editor won't highlight them that way.

        trigger: "dm",
        options: "tAw",
        description: "Display Math",
        replacement: (match, { view, options, range }) => {
            const line = view.state.doc.lineAt(range.to);
            const tree = require("latex-suite").modifiedSyntaxTree(view.state);
            const toNode = tree.resolveInner(range.to, -1);
            if (!["Paragraph", "Task"].includes(toNode.name)) return false;
            // last character in match isn't inserted in the document yet.
            const before = line.text.slice(
                0,
                range.to - line.from - match.length + 1,
            );
            const after = line.text.slice(range.to - line.from);
            const firstNonWhitespace = before.search(/\S/);
            const isEmptyStart = firstNonWhitespace === -1;
            const isEmptyEnd = !/\S/.test(after);
            if (!isEmptyEnd) return false;

            if (isEmptyEnd && isEmptyStart) {
                return "$$\n$0\n$$";
            } else if (isEmptyStart) {
                return "$$\n$0\n$$\n";
            }
            let node;
            for (
                node = tree.resolveInner(firstNonWhitespace + line.from, 1);
                node.parent &&
                node.parent.from === node.from &&
                !node.parent.type.isTop;
                node = node.parent
            ) {}
            const cursor = node.cursor();
            let inList = false;
            let lastMarkTo = line.from;
            const marks = ["ListMark", "QuoteMark", "TaskMarker"];
            do {
                inList =
                    cursor.name.includes("List") ||
                    (!["Blockquote", "QuoteMark"].includes(cursor.name) &&
                        inList);
                // Text after the last quote/list mark decides whether `$$` needs a new line;
                // in a quote with nothing else (`> dm`) it doesn't, so no empty `>` line is left.
                lastMarkTo = marks.includes(cursor.name)
                    ? cursor.to
                    : lastMarkTo;
            } while (cursor.next() && cursor.node.from < range.to);
            let indent = "";
            let newline = "";
            if (inList) {
                newline = "\n";
                // you can use indent = " ".repeat(3); if you want a proper continuation of the list instead of a lazy one.
                indent = "".repeat(3);
            } else if (/\S/.test(before.slice(lastMarkTo - line.from))) {
                newline = "\n";
            }
            const res = `${newline}${indent}$$\n${indent}$0\n${indent}$$`;
            return res;
        },
    },

    {
        trigger: /([^\\\w])beg/,
        replacement: "[[0]]\\begin{$0}\n$1\n\\end{$0}",
        options: "MA",
    },
    {
        trigger: /([^\\\w])beg/,
        replacement: "[[0]]\\begin{$0} $1 \\end{$0}",
        options: "nA",
    },

    // Dashes
    // {trigger: "--", replacement: "–", options: "tA"},
    // {trigger: "–-", replacement: "—", options: "tA"},
    // {trigger: "—-", replacement: "---", options: "tA"},

    // Greek letters
    { trigger: "@a", replacement: "\\alpha", options: "mA" },
    { trigger: "@b", replacement: "\\beta", options: "mA" },
    { trigger: "@g", replacement: "\\gamma", options: "mA" },
    { trigger: "@G", replacement: "\\Gamma", options: "mA" },
    { trigger: "@d", replacement: "\\delta", options: "mA" },
    { trigger: "@D", replacement: "\\Delta", options: "mA" },
    { trigger: "@e", replacement: "\\epsilon", options: "mA" },
    { trigger: ":e", replacement: "\\varepsilon", options: "mA" },
    { trigger: "@z", replacement: "\\zeta", options: "mA" },
    { trigger: "@t", replacement: "\\theta", options: "mA" },
    { trigger: "@T", replacement: "\\Theta", options: "mA" },
    { trigger: ":t", replacement: "\\vartheta", options: "mA" },
    { trigger: "@i", replacement: "\\iota", options: "mA" },
    { trigger: "@k", replacement: "\\kappa", options: "mA" },
    { trigger: "@l", replacement: "\\lambda", options: "mA" },
    { trigger: "@L", replacement: "\\Lambda", options: "mA" },
    { trigger: "@s", replacement: "\\sigma", options: "mA" },
    { trigger: "@S", replacement: "\\Sigma", options: "mA" },
    { trigger: "@u", replacement: "\\upsilon", options: "mA" },
    { trigger: "@U", replacement: "\\Upsilon", options: "mA" },
    { trigger: "@o", replacement: "\\omega", options: "mA" },
    { trigger: "@O", replacement: "\\Omega", options: "mA" },
    { trigger: "ome", replacement: "\\omega", options: "mA" },
    { trigger: "Ome", replacement: "\\Omega", options: "mA" },

    // Text environment
    { trigger: /\n\s*\"/, replacement: "\n\\text{$0 } $1", options: "mrA" }, // Text at the beginning of a line
    {
        trigger: "text",
        replacement: "\\text{$0}$1",
        options: "mA",
        priority: -1,
    },
    { trigger: '"', replacement: "\\text{$0}$1", options: "mA", priority: -1 },

    // Basic operations
    { trigger: "sr", replacement: "^{2}", options: "mA" },
    { trigger: "cb", replacement: "^{3}", options: "mA" },
    {
        trigger: "rd",
        replacement: "^{$0}$1",
        options: "mA",
        description: "Raise to (D)the power of",
    }, // the `th` in the phrase is spoken like a d so rd for short.
    { trigger: "_", replacement: "_{$0}$1", options: "mA" },
    { trigger: "^", replacement: "^{$0}$1", options: "mA" },
    { trigger: "sts", replacement: "_\\text{$0}", options: "mA" },
    { trigger: "sq", replacement: "\\sqrt{ $0 }$1", options: "mA" },
    {
        trigger: /(\d)rt/,
        replacement: "\\sqrt[[[0]]]{ $0 }$1",
        options: "mA",
        description: "Nth RooT",
    },
    { trigger: "//", replacement: "\\frac{$0}{$1}$2", options: "mA" },
    { trigger: /\bee/, replacement: "e^{ $0 }$1", options: "mA" },
    { trigger: /\bEE/, replacement: "\\exp\\left[$0\\right] ", options: "mA" },
    { trigger: "invs", replacement: "^{-1}", options: "mA" },

    {
        trigger: /([^\\])(exp|log|ln)/,
        replacement: "[[0]]\\[[1]]",
        options: "rmA",
    },
    { trigger: "conj", replacement: "^{*}", options: "mA" },
    { trigger: "Re", replacement: "\\repart{$0}", options: "mA" },
    { trigger: "Im", replacement: "\\impart{$0}", options: "mA" },
    { trigger: "bf", replacement: "\\mathbf{$0}", options: "mA" },
    { trigger: "rm", replacement: "\\mathrm{$0}$1", options: "mA" },

    // More operations
    { trigger: "([a-zA-Z])hat", replacement: "\\hat{[[0]]}", options: "rmA" },
    { trigger: "([a-zA-Z])bar", replacement: "\\bar{[[0]]}", options: "rmA" },
    {
        trigger: "([a-zA-Z])ovl",
        replacement: "\\overline{[[0]]}",
        options: "rmA",
    },
    {
        trigger: "([a-zA-Z])dot",
        replacement: "\\dot{[[0]]}",
        options: "rmA",
        priority: -1,
    },
    {
        trigger: "([a-zA-Z])ddot",
        replacement: "\\ddot{[[0]]}",
        options: "rmA",
        priority: 1,
    },
    {
        trigger: "([a-zA-Z])tilde",
        replacement: "\\tilde{[[0]]}",
        options: "rmA",
    },
    {
        trigger: "([a-zA-Z])und",
        replacement: "\\underline{[[0]]}",
        options: "rmA",
    },
    { trigger: "([a-zA-Z])vec", replacement: "\\vec{[[0]]}", options: "rmA" },
    // \\overrightarrow might look better than \\vec
    // {trigger: "([a-zA-Z])vec", replacement: "\\overrightarrow{[[0]]}", options: "rmA"},
    {
        trigger: "([a-zA-Z]),\\.",
        replacement: "\\mathbf{[[0]]}",
        options: "rmA",
    },
    {
        trigger: "([a-zA-Z])\\.,",
        replacement: "\\mathbf{[[0]]}",
        options: "rmA",
    },
    {
        trigger: "\\\\(${GREEK}),\\.",
        replacement: "\\boldsymbol{\\[[0]]}",
        options: "rmA",
    },
    {
        trigger: "\\\\(${GREEK})\\.,",
        replacement: "\\boldsymbol{\\[[0]]}",
        options: "rmA",
    },

    { trigger: "hat", replacement: "\\hat{$0}$1", options: "mA" },
    { trigger: "bar", replacement: "\\bar{$0}$1", options: "mA" },
    { trigger: "ovl", replacement: "\\overline{$0}$1", options: "mA" },
    { trigger: "dot", replacement: "\\dot{$0}$1", options: "mA", priority: -1 },
    { trigger: "ddot", replacement: "\\ddot{$0}$1", options: "mA" },
    { trigger: "cdot", replacement: "\\cdot", options: "mA" },
    { trigger: "tilde", replacement: "\\tilde{$0}$1", options: "mA" },
    { trigger: "und", replacement: "\\underline{$0}$1", options: "mA" },
    { trigger: "vec", replacement: "\\vec{$0}$1", options: "mA" },
    // {trigger: "vec", replacement: "\\overrightarrow{$0}$1", options: "mA"},
    {
        trigger: "pmod",
        replacement: "\\pmod{${0:n}}$1",
        options: "mA",
        description: "Parenthesized modulo (\\pmod{n})",
    },

    // Auto letter subscript and add space after other macros
    //
    // - x3 -> x_{3}
    // - \alpha3 -> \alpha_{3}
    // - \leq -> \leq 1
    {
        trigger: /(\\?)([A-Za-z]+)(\d)/,
        replacement: (match) => {
            const isMacro = match[1] === "\\";
            const digit = match[3];
            if (!isMacro) {
                const variable = match[2];
                return `${variable}_{${digit}}`;
            }
            const greek = require("latex-suite").snippetVariables["${GREEK}"];
            const greek_pattern = new RegExp("^(?:" + greek + ")$");
            const macro_name = match[2];
            if (greek_pattern.test(macro_name)) {
                return `\\${macro_name}_{${digit}}`;
            } else {
                return `\\${macro_name} ${digit}`;
            }
        },
        options: "rmA",
        priority: -1,
        excludedMacros: ["pu", "ce"],
        description:
            "Auto letter subscript for variables and greek letters, add space after other macros",
    },
    // x_{3}4 -> x_{34}, \alpha_{3}4 -> \alpha_{34}
    {
        trigger: "(\\\\${GREEK}|[A-Za-z])_{(\\d+)}(\\d)",
        replacement: "[[0]]_{[[1]][[2]]}",
        options: "rmA",
        priority: -1,
        description: "Combine subscripts for variables and greek letters",
    },

    // \dot{x}3 -> \dot{x}_{3}, \dot{\alpha}3 -> \dot{\alpha}_{3}
    // \dot{x}_{3}4 -> \dot{x}_{34}
    {
        trigger:
            "\\\\(${ACCENT})\\{(\\\\${GREEK}|[A-Za-z])\\}(?:_\\{(\\d+)\\})?(\\d)",
        replacement: "\\[[0]]{[[1]]}_{[[2]][[3]]}",
        options: "rmA",
        priority: -1,
    },

    // \dot{\vec{a}}3 -> \dot{\vec{a}}_{3}
    // \dot{\vec{a}}_{3}4 -> \dot{\vec{a}}_{34}
    {
        trigger:
            "\\\\(${ACCENT})\\{\\\\(${ACCENT})\\{(\\\\${GREEK}|[A-Za-z])\\}\\}(?:_\\{(\\d+)\\})?(\\d)",
        replacement: "\\[[0]]{\\[[1]]{[[2]]}}_{[[3]][[4]]}",
        options: "rmA",
        priority: -1,
    },

    { trigger: "xnn", replacement: "x_{n}", options: "mA" },
    { trigger: "\\xii", replacement: "x_{i}", options: "mA", priority: 1 },
    { trigger: "xjj", replacement: "x_{j}", options: "mA" },
    { trigger: "xp1", replacement: "x_{n+1}", options: "mA" },
    { trigger: "ynn", replacement: "y_{n}", options: "mA" },
    { trigger: "yii", replacement: "y_{i}", options: "mA" },
    { trigger: "yjj", replacement: "y_{j}", options: "mA" },

    // Symbols
    { trigger: "ooo", replacement: "\\infty", options: "mA" },
    { trigger: "sum", replacement: "\\sum", options: "mA" },
    { trigger: "prod", replacement: "\\prod", options: "mA" },
    {
        trigger: "dsum",
        replacement: "\\sum_{${0:i}=${1:1}}^{${2:N}} $3",
        options: "mA",
    },
    {
        trigger: "ddsum",
        replacement: "\\sum_{${0:x}\\in \\mathcal{${1:X}}} $2",
        options: "mA",
    },
    {
        trigger: "dprod",
        replacement: "\\prod_{${0:i}=${1:1}}^{${2:N}} $3",
        options: "mA",
    },
    {
        trigger: "lim",
        replacement: "\\lim_{ ${0:n} \\to ${1:\\infty} } $2",
        options: "mA",
    },
    { trigger: "+-", replacement: "\\pm", options: "mA" },
    { trigger: "-+", replacement: "\\mp", options: "mA" },
    { trigger: "...", replacement: "\\dots", options: "mA" },
    { trigger: ":::", replacement: "\\vdots", options: "mA" },
    { trigger: ".:", replacement: "\\ddots", options: "mA" },
    { trigger: ":.", replacement: "\\ddots", options: "mA" },
    { trigger: "nabl", replacement: "\\nabla", options: "mA" },
    // The operator nabla is also called del, but using "del" as a trigger conflicts with the greek letter delta.
    // {trigger: "del", replacement: "\\nabla", options: "mA"},
    { trigger: "xx", replacement: "\\times", options: "mA" },
    { trigger: "**", replacement: "\\cdot", options: "mA" },
    { trigger: "para", replacement: "\\parallel", options: "mA" },
    { trigger: "deg", replacement: "\\degree", options: "mA" },

    { trigger: "===", replacement: "\\equiv", options: "mA" },
    { trigger: "!=", replacement: "\\neq", options: "mA" },
    { trigger: ">=", replacement: "\\geq", options: "mA" },
    { trigger: "<=", replacement: "\\leq", options: "mA" },
    { trigger: ">>", replacement: "\\gg", options: "mA" },
    { trigger: "<<", replacement: "\\ll", options: "mA" },
    { trigger: "~~", replacement: "\\sim", options: "mA" },
    { trigger: "~=", replacement: "\\simeq", options: "mA" },
    { trigger: "prop", replacement: "\\propto", options: "mA" },

    { trigger: "<->", replacement: "\\leftrightarrow ", options: "mA" },
    {
        trigger: "->",
        replacement: "\\to",
        options: "mA",
        excludedMacros: ["ce"],
    },
    {
        trigger: "<-",
        replacement: "\\gets",
        options: "mA",
        excludedMacros: ["ce"],
    },
    { trigger: "iff", replacement: "\\Leftrightarrow", options: "mA" },
    { trigger: "!>", replacement: "\\mapsto", options: "mA" },
    { trigger: "=>", replacement: "\\implies", options: "mA" },
    { trigger: "=!>", replacement: "\\centernot\\implies", options: "mA" },
    { trigger: "=<", replacement: "\\impliedby", options: "mA" },
    { trigger: "=!<", replacement: "\\centernot\\impliedby", options: "mA" },

    { trigger: "and", replacement: "\\cap", options: "wmA" },
    { trigger: "orr", replacement: "\\cup", options: "mA" },
    { trigger: "inn", replacement: "\\in", options: "mA" },
    { trigger: "notin", replacement: "\\not\\in", options: "mA" },
    { trigger: "\\\\\\", replacement: "\\setminus", options: "mA" },
    { trigger: "sub=", replacement: "\\subseteq", options: "mA" },
    { trigger: "sup=", replacement: "\\supseteq", options: "mA" },
    { trigger: "eset", replacement: "\\emptyset", options: "mA" },
    {
        trigger: /(n?)e\\xi sts/,
        replacement: "\\[[0]]exists",
        options: "mA",
        priority: 1,
    },

    { trigger: "LL", replacement: "\\mathcal{L}", options: "mA" },
    { trigger: "HH", replacement: "\\mathcal{H}", options: "mA" },
    { trigger: "CC", replacement: "\\C^{$0}", options: "mA" },
    // RR -> \R, with an exponent only if one is typed. RR first inserts the marker \R{}
    // (so a hand-typed \Re, \Rp, \Rightarrow, ... is never touched), and the next
    // character resolves it:
    //   letter/digit  -> \R^{n|}   exponent, cursor inside
    //   ^             -> \R^{|}    empty exponent, cursor inside
    //   anything else -> \R x|     space, then the character
    //   space         -> \R{} |, and the next character x makes it \R x| (a snippet can't
    //                    end in a space: "removeSnippetWhitespace" trims it in inline math)
    // This avoids an empty \R^{}, which breaks the math preview at the end of inline math.
    { trigger: "RR", replacement: "\\R{}", options: "mA" },
    {
        trigger: /\\R\{\}([a-zA-Z0-9])/,
        replacement: "\\R^{[[0]]$0}",
        options: "rmA",
        priority: 1,
    },
    {
        trigger: /\\R\{\}\^/,
        replacement: "\\R^{$0}",
        options: "rmA",
        priority: 1,
    },
    {
        trigger: /\\R\{\}([^a-zA-Z0-9\s^])/,
        replacement: "\\R [[0]]",
        options: "rmA",
        priority: 1,
    },
    {
        trigger: /\\R\{\}\s+(\S)/,
        replacement: "\\R [[0]]",
        options: "rmA",
        priority: 1,
    },
    { trigger: "R+ ", replacement: "\\Rp^{$0}", options: "mA" },
    { trigger: "R++", replacement: "\\Rpp^{$0}", options: "mA" },
    { trigger: "ZZ", replacement: "\\Z", options: "mA" },
    { trigger: "NN", replacement: "\\N", options: "mA" },
    { trigger: "QQ", replacement: "\\mathbb{Q}", options: "mA" },

    // Handle spaces and backslashes

    // Snippet variables can be used as shortcuts when writing snippets.
    // For example, ${GREEK} below is shorthand for "alpha|beta|gamma|Gamma|delta|..."
    // You can edit snippet variables under the Advanced snippet section.

    {
        trigger: "([^\\\\])(${GREEK})",
        replacement: "[[0]]\\[[1]]",
        options: "rmA",
        description: "Add backslash before Greek letters",
    },
    {
        trigger: "([^\\\\])(${SYMBOL})",
        replacement: "[[0]]\\[[1]]",
        options: "rmA",
        description: "Add backslash before symbols",
    },

    {
        trigger: "\\\\(${GREEK}|${SYMBOL}) sr",
        replacement: "\\[[0]]^{2}",
        options: "rmA",
    },
    {
        trigger: "\\\\(${GREEK}|${SYMBOL}) cb",
        replacement: "\\[[0]]^{3}",
        options: "rmA",
    },
    {
        trigger: "\\\\(${GREEK}|${SYMBOL}) rd",
        replacement: "\\[[0]]^{$0}$1",
        options: "rmA",
    },
    {
        trigger: "\\\\(${GREEK}) hat",
        replacement: "\\hat{\\[[0]]}",
        options: "rmA",
    },
    {
        trigger: "\\\\(${GREEK}) dot",
        replacement: "\\dot{\\[[0]]}",
        options: "rmA",
    },
    {
        trigger: "\\\\(${GREEK}) bar",
        replacement: "\\bar{\\[[0]]}",
        options: "rmA",
    },
    {
        trigger: "\\\\(${GREEK}) ovl",
        replacement: "\\overline{\\[[0]]}",
        options: "rmA",
    },
    {
        trigger: "\\\\(${GREEK}) vec",
        replacement: "\\vec{\\[[0]]}",
        options: "rmA",
    },
    // \\overrightarrow might look better than \\vec
    // {trigger: "\\\\(${GREEK}) vec", replacement: "\\overrightarrow{\\[[0]]}", options: "rmA"},
    {
        trigger: "\\\\(${GREEK}) tilde",
        replacement: "\\tilde{\\[[0]]}",
        options: "rmA",
    },
    {
        trigger: "\\\\(${GREEK}) und",
        replacement: "\\underline{\\[[0]]}",
        options: "rmA",
    },

    // Derivatives and integrals
    {
        trigger: "par/",
        replacement: "\\frac{ \\partial ${0:y} }{ \\partial ${1:x} } $2",
        options: "mA",
        priority: 100,
    },
    {
        trigger: /par([0-9])/,
        replacement:
            "\\frac{ \\partial^{[[0]]} ${0:y} }{ \\partial ${1:x}^{[[0]]} } $2",
        options: "mA",
    },
    {
        trigger: /parn/,
        replacement:
            "\\frac{ \\partial^{${0:n}} ${1:y} }{ \\partial ${2:x}^{${0:n}} } $2",
        options: "mA",
    },
    {
        trigger: /pa([A-Za-z])([A-Za-z])/,
        replacement: "\\frac{ \\partial [[0]] }{ \\partial [[1]] } ",
        options: "rm",
    },
    { trigger: "ddt", replacement: "\\frac{\\d }{\\d t} ", options: "mA" },
    { trigger: "dxdt", replacement: "\\frac{\\d $0}{\\d t} ", options: "mA" },

    {
        trigger: /([^:])int/,
        replacement: "[[0]]\\int",
        options: "mA",
        priority: -1,
    },
    {
        trigger: ":int",
        replacement: "\\int $0 \\, \\d ${1:x} $2",
        options: "mA",
    },
    {
        trigger: "dint",
        replacement: "\\int_{${0:0}}^{${1:1}} $2 \\, \\d ${3:x} $4",
        options: "mA",
        description: "Definite integral",
    },
    {
        trigger: "ddint",
        replacement: "\\int_{${0:\\set{X}}} $1 \\, \\d ${2:x} $3",
        options: "mA",
        description: "Definite integral over a set",
    },
    { trigger: "oint", replacement: "\\oint", options: "mA" },
    { trigger: "iint", replacement: "\\iint", options: "mA" },
    { trigger: "iiint", replacement: "\\iiint", options: "mA" },
    {
        trigger: "oinf",
        replacement: "\\int_{0}^{\\infty} $0 \\, \\d ${1:x} $2",
        options: "mA",
    },
    {
        trigger: "infi",
        replacement: "\\int_{-\\infty}^{\\infty} $0 \\, \\d ${1:x} $2",
        options: "mA",
    },

    // Trigonometry
    {
        trigger: /([^\\])(arcsin|sin|arccos|cos|arctan|tan|csc|sec|cot)/,
        replacement: "[[0]]\\[[1]]",
        options: "rmA",
        description: "Add backslash before trig funcs",
    },
    {
        trigger: /(arccsc|arcsec|arccot)/,
        replacement: "\\operatorname{[[0]]}$0",
        options: "mA",
        description:
            "Inverse trig functions, Are not built-in MathJax functions",
        priority: 1,
    },

    // Visual operations
    {
        trigger: "U",
        replacement: "\\underbrace{ ${VISUAL} }_{ \\mathclap{\\substack{$0}} }",
        options: "mv",
    },
    {
        trigger: "F",
        replacement: "\\phantom{ ${VISUAL} }",
        options: "mv",
    },
    {
        trigger: "O",
        replacement: "\\overbrace{ ${VISUAL} }^{ \\mathclap{\\substack{$0}} }",
        options: "mv",
    },
    {
        trigger: "B",
        replacement: "\\underset{ \\mathclap{\\substack{$0}} }{ ${VISUAL} }",
        options: "mv",
    },
    { trigger: "C", replacement: "\\cancel{ ${VISUAL} }", options: "mv" },
    { trigger: "|", replacement: "\\abs{ ${VISUAL} }", options: "mv" },
    {
        trigger: "h",
        replacement: "\\hat{${VISUAL}}",
        options: "mv",
        description: "Put a hat over the selection",
    },
    {
        trigger: "v",
        replacement: "\\v{${VISUAL}}",
        options: "mv",
        description: "Make a bold vector",
    },
    {
        trigger: "K",
        replacement: "\\cancelto{ $0 }{ ${VISUAL} }",
        options: "mv",
    },
    { trigger: "S", replacement: "\\sqrt{ ${VISUAL} }", options: "mv" },

    // Physics
    { trigger: "kbt", replacement: "k_{B} T", options: "mA" },
    { trigger: "msun", replacement: "M_{\\odot}", options: "mA" },
    { trigger: "Trot", replacement: "\\rotke ", options: "mA" },

    // Orbital mechanics
    { trigger: "Earth", replacement: "\\Earth ", options: "mA" },
    { trigger: "Sun", replacement: "\\Sun ", options: "mA" },

    // Quantum mechanics
    { trigger: "dag", replacement: "^{\\dagger}", options: "mA" },
    { trigger: "o+", replacement: "\\oplus ", options: "mA" },
    { trigger: "ox", replacement: "\\otimes ", options: "wmA" },
    { trigger: "bra", replacement: "\\bra{$0} $1", options: "mA" },
    { trigger: "ket", replacement: "\\ket{$0} $1", options: "mA" },
    { trigger: "brk", replacement: "\\braket{ $0 | $1 } $2", options: "mA" },
    {
        trigger: "outer",
        replacement: "\\ket{${0:\\psi}} \\bra{${0:\\psi}} $1",
        options: "mA",
    },

    // Chemistry
    { trigger: "pu", replacement: "\\pu{ $0 }", options: "mA" },
    { trigger: "cee", replacement: "\\ce{ $0 }", options: "mA" },
    { trigger: "he4", replacement: "{}^{4}_{2}He ", options: "mA" },
    { trigger: "he3", replacement: "{}^{3}_{2}He ", options: "mA" },
    {
        trigger: "iso",
        replacement: "{}^{${0:4}}_{${1:2}}${2:He}",
        options: "mA",
    },

    // Environments
    // Here the regex syntax [pbBvV]mat is used to match pmat, bmat, Bmat, vmat, Vmat
    {
        trigger: /([pbBvV]mat)/,
        replacement: "\\begin{[[0]]rix}\n$0\n\\end{[[0]]rix}",
        options: "rMA",
        description: "Matrix environments with new lines",
    },
    {
        trigger: /(matrix|cases|array)/,
        replacement: "\\begin{[[0]]}\n$0\n\\end{[[0]]}",
        options: "rMA",
        description: "Miscellaneous environments with new lines",
    },
    {
        trigger: /([pbBvV]mat)/,
        replacement: "\\begin{[[0]]rix}$0\\end{[[0]]rix}",
        options: "rnA",
    },
    {
        trigger: /(matrix|cases|align|array)/,
        replacement: "\\begin{[[0]]}$0\\end{[[0]]}",
        options: "rnA",
    },
    // since mathjax v4, aligned is less strict than align.
    {
        trigger: "align",
        replacement: "\\begin{aligned}\n$0\n\\end{aligned}",
        options: "rMA",
    },
    {
        trigger: "align",
        replacement: "\\begin{aligned}$0\\end{aligned}",
        options: "nA",
    },

    // Brackets
    { trigger: "avg", replacement: "\\langle $0 \\rangle $1", options: "mA" },
    {
        trigger: "norm",
        replacement: "\\norm{$0} ",
        options: "mA",
        priority: 1,
    },
    {
        trigger: "Lnorm",
        replacement: "\\norm[$0]{$1} ",
        options: "mA",
        priority: 1,
    },
    {
        trigger: "Norm",
        replacement: "\\lVert $0 \\rVert $1",
        options: "mA",
        priority: 1,
    },
    { trigger: "ceil", replacement: "\\lceil $0 \\rceil $1", options: "mA" },
    { trigger: "floor", replacement: "\\lfloor $0 \\rfloor $1", options: "mA" },
    // For the modulo operator, see the section "More operations" above
    { trigger: "mod", replacement: "|$0|$1", options: "mA" },
    { trigger: "(", replacement: "(${VISUAL})", options: "mv" },
    { trigger: "[", replacement: "[${VISUAL}]", options: "mv" },
    { trigger: "{", replacement: "{${VISUAL}}", options: "mv" },
    { trigger: ":{", replacement: "\\{$0\\}", options: "mA" },
    { trigger: "(", replacement: "($0)$1", options: "mA" },
    { trigger: "{", replacement: "{$0}$1", options: "mA" },
    { trigger: "[", replacement: "[$0]$1", options: "mA" },
    { trigger: "lr(", replacement: "\\left( $0 \\right) $1", options: "mA" },
    {
        trigger: "lr{",
        replacement: "\\left\\{ $0 \\right\\} $1",
        options: "mA",
    },
    { trigger: "lr[", replacement: "\\left[ $0 \\right] $1", options: "mA" },
    { trigger: "lr|", replacement: "\\left| $0 \\right| $1", options: "mA" },
    { trigger: "lra", replacement: "\\left< $0 \\right> $1", options: "mA" },
    {
        // \big( -> \big( | \big), \bigl[ -> \bigl[ | \bigr], \left\langle -> \left\langle | \right\rangle, ...
        // Priority beats the plain "(" / "[" / "{" auto-close and the macro catch-all (priority 3).
        trigger:
            /(left|(?:big|Big|bigg|Bigg)l?)(\(|\[|\\\{|\\\||\||\\langle|\\lvert|\\lVert|\\lfloor|\\lceil|\\lbrace|\\lbrack)/,
        replacement: (match) => {
            const [, size, open] = match;
            const close = {
                "(": ")",
                "[": "]",
                "\\{": "\\}",
                "\\|": "\\|",
                "|": "|",
                "\\langle": "\\rangle",
                "\\lvert": "\\rvert",
                "\\lVert": "\\rVert",
                "\\lfloor": "\\rfloor",
                "\\lceil": "\\rceil",
                "\\lbrace": "\\rbrace",
                "\\lbrack": "\\rbrack",
            }[open];
            const closeSize =
                size === "left" ? "right" : size.replace(/l$/, "r");
            return `\\${size}${open} $0 \\${closeSize}${close} $1`;
        },
        options: "rmA",
        priority: 4,
        description: "Auto-close sized delimiters",
    },

    // Misc

    // Automatically convert standalone letters in text to math (except a, A, I).
    // (Un-comment to enable)
    // {trigger: /([^'])\b([B-HJ-Zb-z])\b([\n\s.,?!:'])/, replacement: "[[0]]$[[1]]$[[2]]", options: "tA"},

    // Automatically convert Greek letters in text to math.
    // {trigger: "(${GREEK})([\\n\\s.,?!:'])", replacement: "$\\[[0]]$[[1]]", options: "rtAw"},

    // Automatically convert text of the form "x=2" and "x=n+1" to math.
    // {trigger: /([A-Za-z]=\d+)([\n\s.,?!:'])/, replacement: "$[[0]]$[[1]]", options: "rtAw"},
    // {trigger: /([A-Za-z]=[A-Za-z][+-]\d+)([\n\s.,?!:'])/, replacement: "$[[0]]$[[1]]", options: "tAw"},

    // Disable automatic snippets while typing macros
    // This is a catch all rule that may disable other snippets in some cases.
    // Increase the priority of the snippets that shouldn't be disabled.
    // {trigger: /(\\[A-Za-z]+)/, replacement: "[[0]]$0", options: "mAU", priority: 100, description: "Disable snippets while typing macros"},

    // Disable snippets while typing macros, doesn't insert an undo stop because of the option "U", thus its treated normal typing.
    // like \top -> \top but \tox -> \to x as \tox is not a macro but \top is.
    // In order to add your custom macros to the list, you can do require("latex-suite").ALL_MACROS.push("\\my_macro") at the top or bottom of this file.
    // outside this function and array.
    {
        trigger: /\\[A-Za-z]{2,}/,
        replacement: function (match) {
            /** @type {string} */
            const string = match[0];
            const trigger = string.slice(1);

            const names = require("latex-suite").ALL_MACROS;
            if (names.some((name) => name.startsWith(string))) {
                return string;
            }
            return false;
        },
        options: "mAU",
        priority: 3,
        description: "Disable snippets while typing macros",
    },
    // Add space after macros if not part of another macro
    {
        trigger: /\\[A-Za-z]{2,}/,
        replacement: function (match) {
            /** @type {string} */
            const string = match[0];
            const trigger = string.slice(1);

            const names = require("latex-suite").ALL_MACROS;
            if (!names.some((name) => name.startsWith(string))) {
                const macro = trigger.slice(0, -1);
                const letter = trigger.slice(-1);
                return "\\" + macro + " " + letter;
            }
            return false;
        },
        options: "mA",
        priority: 3,
        description: "Insert space after macros if not part of another macro",
    },

    // Snippet replacements can have placeholders.
    {
        trigger: "tayl",
        replacement:
            "${0:f}(${1:x} + ${2:h}) = ${0:f}(${1:x}) + ${0:f}'(${1:x})${2:h} + ${0:f}''(${1:x}) \\frac{${2:h}^{2}}{2!} + \\dots$3",
        options: "mA",
        description: "Taylor expansion",
    },

    // Snippet replacements can also be JavaScript functions.
    // See the documentation for more information.
    {
        trigger: /iden(\d)/,
        replacement: (match) => {
            const n = match[1];

            let arr = [];
            for (let j = 0; j < n; j++) {
                arr[j] = [];
                for (let i = 0; i < n; i++) {
                    arr[j][i] = i === j ? 1 : 0;
                }
            }

            let output = arr.map((el) => el.join(" & ")).join(" \\\\\n");
            output = `\\begin{pmatrix}\n${output}\n\\end{pmatrix}`;
            return output;
        },
        options: "mA",
        description: "N x N identity matrix",
    },

    // Formatting.
    {
        trigger: "quad",
        replacement: "\\quad ",
        options: "mA",
        description: "1em space",
    },
    {
        trigger: "qquad",
        replacement: "\\qquad ",
        options: "mA",
        description: "2em space",
    },

    // Generic math.
    {
        trigger: "by",
        replacement: "\\by ",
        options: "mA",
    },
    {
        trigger: "def",
        replacement: "\\define ",
        options: "mA",
        description: "defined as",
    },
    {
        trigger: "equiv",
        replacement: "\\equiv ",
        options: "mA",
        description: "equivalent",
    },
    {
        trigger: "cursive",
        replacement: "\\mathcal\{$0\}",
        options: "mA",
    },
    {
        trigger: "set",
        replacement: "\\set\{$0\}",
        options: "mA",
    },
    {
        trigger: "blackboard",
        replacement: "\\mathbb\{$0\}",
        options: "mA",
    },
    {
        trigger: "frac",
        replacement: "\\frac\{$0\}\{$1\}",
        options: "mA",
    },
    {
        trigger: "||",
        replacement: "\\abs{$0} $1",
        options: "mA",
        description: "Absolute value",
    },
    {
        trigger: "to",
        replacement: "\\to ",
        options: "mA",
        description: "To",
    },
    {
        trigger: "seq",
        replacement: "\\sequence{$0}[${1:i}=${2:1}][${3:N}] $4",
        options: "mA",
        description: "Sequence",
    },
    {
        trigger: "! ",
        replacement: "\\unique ",
        options: "mA",
    },
    {
        // Only a standalone "o", not the end of a word like "to" or "\pho".
        trigger: /(?<![a-zA-Z\\])o /,
        replacement: "\\compose ",
        options: "mA",
    },
    {
        trigger: "1f",
        replacement: "\\idfunc{$0} ",
        options: "mA",
    },
    {
        trigger: "op",
        replacement: "\\op{$0} ",
        options: "mA",
        description: "Operator",
    },
    {
        // C1, C2, Cn, Ck, ... -> \Continuous{1}{}. Not after a letter or a
        // backslash (e.g. \Cn), and not "Co" so that "Cov" still works.
        trigger: /(?<![A-Za-z\\])C([0-9]|[a-np-z])/,
        replacement: "\\continuous{[[0]]}[$0]",
        options: "rmA",
        description: "Continuously differentiable functions",
    },
    {
        trigger: "smooth",
        replacement: "\\smooth[$0]",
        options: "mA",
        description: "Smooth functions",
    },
    { trigger: "mathrel", replacement: "\\mathrel{$0} ", options: "mA" },
    { trigger: "phantom", replacement: "\\phantom{$0} ", options: "mA" },

    // Statistics.
    {
        trigger: /(?<![A-Za-z\\])pr /,
        replacement: "\\prob{$0} ",
        options: "rmA",
        description: "Probability",
    },
    {
        trigger: "Ex",
        replacement: "\\expect{$0} ",
        options: "mA",
        description: "Expected value",
    },
    {
        trigger: "Var",
        replacement: "\\variance{$0} ",
        options: "mA",
        description: "Variance",
    },
    {
        trigger: "Cov",
        replacement: "\\covariance{$0}{$1} ",
        options: "mA",
        description: "Covariance",
    },
    {
        trigger: "corr",
        replacement: "\\correlation{$0}{$1} ",
        options: "mA",
        description: "Correlation",
    },
    {
        trigger: "acorr",
        replacement: "\\autocorrelation{$1}{$2}[${0:x}] $3",
        options: "mA",
        description: "Autocorrelation",
    },
    {
        trigger: "acov",
        replacement: "\\autocovariance{$1}{$2}[${0:x}] $3",
        options: "mA",
        description: "Autocovariance",
    },
    {
        trigger: "stdv",
        replacement: "\\stddev{$0} ",
        options: "mA",
        description: "Standard deviation",
    },
    {
        trigger: "mean",
        replacement: "\\mean{$0} ",
        options: "mA",
        description: "Mean",
    },
    {
        trigger: "sim",
        replacement: "\\sim ",
        options: "mA",
    },
    {
        trigger: "GRV",
        replacement: "\\GRV{${0:\\mu}}{${1:\\Sigma}} ",
        options: "mA",
        description: "Gaussian Random Variable",
    },
    {
        trigger: "URV",
        replacement: "\\URV{${0:0}}{${1:1}} ",
        options: "mA",
        description: "Uniform Random Variable",
    },
    {
        trigger: "dirac",
        replacement: "\\dirac($0) ",
        options: "mA",
        description: "Dirac delta function",
    },

    // Calculus.
    {
        trigger: ":d",
        replacement: "\\d ",
        options: "mA",
        description: "upright d",
    },
    {
        trigger: "dd/",
        replacement: "\\dd{${0:y}}{${1:x}} $2",
        options: "mA",
        description: "dx/dy with custom x and y",
        priority: 100,
    },
    {
        trigger: "ddn/",
        replacement: "\\dd[${0:2}]{${1:y}}{${2:x}} ",
        options: "mA",
        description: "d^nx/dy^n with custom x, y, and n",
        priority: 100,
    },
    {
        trigger: "grad",
        replacement: "\\grad[$0] $1",
        options: "mA",
        description: "Gradient",
    },
    {
        trigger: "DD",
        replacement: "\\Diff ",
        options: "mA",
    },

    // Control systems.
    {
        trigger: "cl",
        replacement: "\\cl ",
        options: "mA",
        description: "Closed-loop",
    },
    {
        trigger: "ss",
        replacement: "\\ss ",
        options: "mA",
        description: "Steady-state",
    },
    {
        trigger: "LT",
        replacement: "\\Laplace{$0}",
        options: "mA",
        description: "Laplace transform",
    },
    {
        trigger: "ILT",
        replacement: "\\Laplaceinv{$0}",
        options: "mA",
        description: "Inverse Laplace transform",
    },
    {
        trigger: "ZT",
        replacement: "\\ZTransform{$0}",
        options: "mA",
        description: "Z transform",
    },
    {
        trigger: "IZT",
        replacement: "\\ZTransforminv{$0}",
        options: "mA",
        description: "Inverse Z transform",
    },
    {
        trigger: "tfS",
        replacement: "\\Sensitivity ",
        options: "mA",
        description: "Sensitivity transfer function",
    },
    {
        trigger: "tfT",
        replacement: "\\ComplSensitivity ",
        options: "mA",
        description: "Complementary sensitivity transfer function",
    },
    {
        trigger: "Hinf",
        replacement: "\\mathcal{H}_{\\infty} ",
        options: "mA",
        description: "H-infinity norm",
    },
    {
        trigger: "hinf",
        replacement: "\\norm[\\infty]{$0} ",
        options: "mA",
        description: "H-infinity norm",
    },
    {
        trigger: "wx",
        replacement: "\\omega_{\\times} ",
        options: "mA",
        description: "Crossover frequency",
    },
    {
        trigger: "ctrlmat",
        replacement: "\\\CtrlMatrix ",
        options: "mA",
        description: "Controllability matrix",
    },
    {
        trigger: "obsvmat",
        replacement: "\\\ObsvMatrix ",
        options: "mA",
        description: "Observability matrix",
    },

    // Vectors, frames and derivatives (macros in Latex/preamble.tex).
    {
        trigger: "--",
        replacement: "\\v{$0}$1",
        options: "mA",
        description: "Bold vector",
    },
    {
        trigger: "angv",
        replacement: "\\w_{${0:ab}}$1",
        options: "mA",
        description: "Angular velocity of frame b wrt frame a",
    },
    {
        trigger: "frm",
        replacement: "\\f{${0:a}}$1",
        options: "mA",
        description: "Reference frame {a}",
    },
    {
        trigger: "dfr",
        replacement: "\\ddt[${0:i}] $1",
        options: "mA",
        description: "Time derivative taken in frame {i}",
    },
    {
        trigger: "velf",
        replacement: "\\ddtt[${0:i}][] $1",
        options: "mA",
        description: "First time derivative taken in frame {i}",
    },
    {
        trigger: "accf",
        replacement: "\\ddtt[${0:i}] $1",
        options: "mA",
        description: "Second time derivative taken in frame {i}",
    },

    // Matrices and linear algebra.
    {
        trigger: "Mat",
        replacement: "\\Matrix{$0}$1",
        options: "mA",
        description: "Bracketed matrix",
    },
    {
        trigger: "DMat",
        replacement: "\\diagmat{$0} ",
        options: "mA",
        description: "Diagonal matrix",
        priority: 100,
    },
    {
        trigger: /([A-Za-z)\]}|])T /,
        replacement: "[[0]]\\T ",
        options: "rmA",
        description: "Transpose",
    },
    {
        trigger: /([A-Za-z)\]}|])H /,
        replacement: "[[0]]\\HT ",
        options: "rmA",
        description: "Complex conjugate transpose",
    },
    {
        trigger: "span",
        replacement: "\\linspan ",
        options: "mA",
    },
    {
        trigger: "skw",
        replacement: "\\skew{$0}$1",
        options: "mA",
        description: "Skew-symmetric (cross product) matrix",
    },
    {
        trigger: "skv",
        replacement: "\\skewinv",
        options: "mA",
        description: "Inverse of the skew operator",
    },
    {
        trigger: "pnvr",
        replacement: "\\rpinv",
        options: "mA",
        description: "Right pseudoinverse",
    },
    {
        trigger: "pnvl",
        replacement: "\\lpinv",
        options: "mA",
        description: "Left pseudoinverse",
    },
    {
        trigger: "rnk",
        replacement: "\\rank ",
        options: "mA",
        description: "Rank",
    },
    {
        trigger: "nlty",
        replacement: "\\nullity ",
        options: "mA",
        description: "Nullity",
    },
    {
        trigger: "nsp",
        replacement: "\\nullspace ",
        options: "mA",
        description: "Null space",
    },
    {
        trigger: "rsp",
        replacement: "\\rangespace ",
        options: "mA",
        description: "Range space",
    },
    {
        trigger: "sbld",
        replacement: "\\setbuilder{$0}{$1}$2",
        options: "mA",
        description: "Set builder {x | P(x)}",
    },
    {
        trigger: "empty",
        replacement: "\\varnothing ",
        options: "mA",
        description: "Empty set",
    },
    {
        trigger: "card",
        replacement: "\\cardinality{$0} ",
        options: "mA",
        description: "Cardinality",
    },
    {
        trigger: "eqc",
        replacement: "\\eqcomment{$0}$1",
        options: "mA",
        description: "Gray comment next to an equation",
    },
    { trigger: /([^\\])(det)/, replacement: "[[0]]\\[[1]]", options: "rmA" },
    { trigger: "trace", replacement: "\\trace ", options: "mA" },
    { trigger: "adj", replacement: "\\adj ", options: "mA" },
    { trigger: "diag", replacement: "\\diag ", options: "mA" },
    { trigger: "spec", replacement: "\\spectrum{$0} $1", options: "mA" },
    { trigger: "dim", replacement: "\\dim ", options: "mA" },
    { trigger: "gml", replacement: "\\geomult{$0} ", options: "mA" },
    { trigger: "aml", replacement: "\\algmult{$0} ", options: "mA" },
    {
        trigger: "SS",
        replacement: "\\Symmetric{$0} $1",
        options: "mA",
        description: "Symmetric matrix",
    },
    {
        trigger: "SPD",
        replacement: "\\SPD{$0} $1",
        options: "mA",
        description: "Symmetric positive definite matrix",
    },
    {
        trigger: "SPSD",
        replacement: "\\SPSD{$0} $1",
        options: "mA",
        description: "Symmetric positive semi-definite matrix",
    },

    // Rotations, rigid bodies and quaternions.
    {
        trigger: "SOO",
        replacement: "\\SO ",
        options: "mA",
        description: "Special orthogonal group SO(3)",
    },
    {
        trigger: "Jin",
        replacement: "\\Inertia ",
        options: "mA",
        description: "Inertia tensor",
    },
    {
        trigger: "quat",
        replacement: "\\q",
        options: "mA",
        description: "Quaternion (\\q[p] for another symbol)",
    },
    {
        trigger: "qww",
        replacement: "\\qw",
        options: "mA",
        description: "Quaternion scalar part",
    },
    {
        trigger: "qvv",
        replacement: "\\qv",
        options: "mA",
        description: "Quaternion vector part",
    },
    {
        trigger: "qcj",
        replacement: "\\qconj",
        options: "mA",
        description: "Quaternion conjugate",
    },
    {
        trigger: "qinv",
        replacement: "\\qinv",
        options: "mA",
        description: "Quaternion inverse",
    },
    {
        trigger: "qmlt",
        replacement: "\\qmul ",
        options: "mA",
        description: "Quaternion multiplication",
    },
    {
        trigger: "qML",
        replacement: "\\qMl{$0}$1",
        options: "mA",
        description: "Left quaternion multiplication matrix",
    },
    {
        trigger: "qMR",
        replacement: "\\qMr{$0}$1",
        options: "mA",
        description: "Right quaternion multiplication matrix",
    },
    {
        trigger: "Expm",
        replacement: "\\Exp ",
        options: "mA",
        description: "Capitalized exponential map",
    },
    {
        trigger: "Logm",
        replacement: "\\Log ",
        options: "mA",
        description: "Capitalized logarithmic map",
    },

    // Optimization
    {
        trigger: "argmax",
        replacement: "\\argmax_{$0} $1",
        options: "mA",
    },
    {
        trigger: "argmin",
        replacement: "\\argmin_{$0} $1",
        options: "mA",
    },
    {
        trigger: "max",
        replacement: "\\max_{$0} $1",
        options: "mA",
    },
    {
        trigger: "min",
        replacement: "\\min_{$0} $1",
        options: "mA",
    },

    // Propulsion.
    { trigger: /(?<![a-zA-Z\\])isp/, replacement: "\\isp ", options: "mA" },
];

// Custom macros from Latex/preamble.tex, so the "disable snippets while typing
// macros" and "insert space after macros" snippets above treat them as macros.
try {
    require("latex-suite").ALL_MACROS.push(
        "\\ddt",
        "\\ddtt",
        "\\curl",
        "\\Matrix",
        "\\skew",
        "\\skewinv",
        "\\lpinv",
        "\\rpinv",
        "\\rank",
        "\\nullity",
        "\\nullspace",
        "\\rangespace",
        "\\col",
        "\\row",
        "\\linspan",
        "\\setbuilder",
        "\\SO",
        "\\Inertia",
        "\\qw",
        "\\qv",
        "\\conj",
        "\\qconj",
        "\\qinv",
        "\\qid",
        "\\qmul",
        "\\qMl",
        "\\qMr",
        "\\qcomm",
        "\\imi",
        "\\imj",
        "\\imk",
        "\\Exp",
        "\\Log",
        "\\eqcomment",
    );
} catch (error) {
    console.error(
        "latex_suite_snippets.js: could not register custom macros",
        error,
    );
}

function addRawConcealMaps() {
    const ls = require("latex-suite");
    // for the full api see the documentation: https://github.com/artisticat1/obsidian-latex-suite/blob/main/DOCS.md#conceal-maps
    ls.addRawConcealMaps({
        cmd_symbols: {
            // example of disabeling conceal for \quad
            quad: null,
        },
    });
}

// addRawConcealMaps()

// IME keyboard switching
// Remove the /**  and * / to uncomment the code below
// see https://github.com/artisticat1/obsidian-latex-suite/blob/main/DOCS.md#IME-keyboards
// and https://github.com/daipeihust/im-select.
/**
const exec = require("child_process ".trim()).execSync;
const ls = require("latex-suite");
window.__latex_suite_math = window.__latex_suite_math || false;
const switch_path = "C:\\im-select.exe";
const non_ime_keyboard = "1033"
const ime_keyboard = () => "2052"
ls.addUpdateHandler(function (ctx, update) {
	// needed for tables and canvas.
	if (!update.view.hasFocus) return;
	const newMath = ctx.inMath();
	if (newMath === window.__latex_suite_math) {
		return;
	}
	window.__latex_suite_math = newMath;
	try {
		if (window.__latex_suite_math) {
			// switch non IME keyboard
			exec(`"${switch_path}" ${non_ime_keyboard}`)
		} else {
			exec(`"${switch_path} ${ime_keyboard()}"`)
			// switch to IME
		}
	} catch (error) {
		console.error("Error switching keyboard:", error);
	}
})
*/
