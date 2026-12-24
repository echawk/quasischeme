"""A plain TeX document for tex2page: sections, text, code, tables, formulas."""
import sys

WORDS = ("river stone lantern market winter orchard ledger copper bridge harbour "
         "clock meadow signal carpet thunder paper engine garden silver window").split()

out = ["\\input tex2page", "\\title{A Generated Book}", ""]
n = 7
for section in range(1, int(sys.argv[2]) + 1):
    out.append(f"\\section{{Part {section}: the {WORDS[section % 20]}}}\\label{{part{section}}}\n")
    for _ in range(4):
        words = []
        for k in range(60):
            n = n * 1103515245 + 12345 & 0x7FFFFFFF
            w = WORDS[(n >> 16) % 20]
            words.append(f"{{\\it {w}}}" if k % 17 == 3 else f"{{\\bf {w}}}" if k % 23 == 5 else w)
        out.append("\n".join(" ".join(words[i:i + 10]) for i in range(0, 60, 10)) + ".\n")
    out.append("\\verb{\n(define (f x)\n  (if (< x 2) x (* x (f (- x 1)))))\n}\n")
    out.append(f"See section \\ref{{part{max(1, section - 1)}}}, where $x_{{{section}}} = y^2 + {section}$.\n")
    out.append("\\itemize\n" + "".join(f"\\item {w} and {{\\tt {w}}}\n" for w in WORDS[:4]) + "\\enditemize\n")
out.append("\\bye")
open(sys.argv[1], "w").write("\n".join(out) + "\n")
