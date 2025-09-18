from __future__ import annotations
import sys, re
from dataclasses import dataclass
from typing import List, Dict, Any, Tuple, Callable, Optional

@dataclass
class Relation:
    name: str
    attrs: List[str]
    rows: List[Dict[str, Any]]

    def copy(self, name: Optional[str] = None) -> 'Relation':
        return Relation(name or self.name, list(self.attrs), [dict(r) for r in self.rows])

    def _as_table(self) -> str:
        widths = {a: max(len(a), *(len(str(r.get(a, ""))) for r in self.rows)) for a in self.attrs}
        header = "\t".join(a.ljust(widths[a]) for a in self.attrs)
        lines = [header]
        for r in self.rows:
            lines.append("\t".join(str(r.get(a, "")).ljust(widths[a]) for a in self.attrs))
        return "\n".join(lines)

    def __str__(self) -> str:
        tup_lines = []
        for r in self.rows:
            tup_lines.append("  " + ", ".join(_fmt_value(r.get(a, "")) for a in self.attrs))
        text = f"{self.name} = {{{', '.join(self.attrs)}\n" + "\n".join(tup_lines) + "\n}"
        return text + "\n\n" + self._as_table()

def _fmt_value(v: Any) -> str:
    if isinstance(v, str):
        if re.search(r'[,\s{}()]', v) or not re.match(r'^[A-Za-z0-9_.-]+$', v):
            return f'"{v}"'
        return v
    return str(v)

def tokenize_csv_like(line: str) -> List[str]:
    parts, buf, inq = [], [], False
    i = 0
    while i < len(line):
        c = line[i]
        if c == '"':
            inq = not inq; i += 1; continue
        if c == ',' and not inq:
            parts.append("".join(buf).strip()); buf=[]; i+=1; continue
        buf.append(c); i+=1
    if buf: parts.append("".join(buf).strip())
    return parts

def parse_value(tok: str) -> Any:
    tok = tok.strip()
    if len(tok)>=2 and tok[0]=='"' and tok[-1]=='"': return tok[1:-1]
    if re.fullmatch(r'[-+]?\d+', tok):
        try: return int(tok)
        except: pass
    if re.fullmatch(r'[-+]?\d*\.\d+', tok):
        try: return float(tok)
        except: pass
    return tok

REL_DEF_RE = re.compile(
    r'(?P<name>[A-Za-z_][A-Za-z0-9_]*)\s*\('
    r'(?P<attrs>[^)]*)\)\s*=\s*\{(?P<body>.*?)\}',
    re.DOTALL
)

def parse_relations(text: str) -> Dict[str, Relation]:
    rels: Dict[str, Relation] = {}
    for m in REL_DEF_RE.finditer(text):
        name = m.group('name')
        attrs = [a.strip() for a in tokenize_csv_like(m.group('attrs').strip()) if a.strip()]
        body = m.group('body').strip()
        rows: List[Dict[str, Any]] = []
        for line in body.splitlines():
            line = line.strip()
            if not line: continue
            if line.endswith(','): line = line[:-1]
            parts = tokenize_csv_like(line)
            if len(parts) != len(attrs):
                raise ValueError(f"Row arity mismatch in relation {name}: {parts} vs header {attrs}")
            row = {attrs[i]: parse_value(parts[i]) for i in range(len(attrs))}
            rows.append(row)
        rels[name] = Relation(name, attrs, rows)
    return rels

OPERATORS = {'=':4,'!=':4,'<':4,'<=':4,'>':4,'>=':4,'AND':2,'OR':1,'NOT':3}

def _pred_tokenize(expr: str) -> List[str]:
    expr = expr.strip()
    tokens: List[str] = []; i=0
    while i < len(expr):
        c = expr[i]
        if c.isspace(): i+=1; continue
        if c in '()': tokens.append(c); i+=1; continue
        if c == '"':
            j=i+1
            while j<len(expr) and expr[j] != '"': j+=1
            if j>=len(expr): raise ValueError("Unterminated string literal")
            tokens.append(expr[i:j+1]); i=j+1; continue
        if expr.startswith(('<=','>=','!='), i):
            tokens.append(expr[i:i+2]); i+=2; continue
        if c in '=<>': tokens.append(c); i+=1; continue
        m = re.match(r'[A-Za-z_][A-Za-z0-9_\.]*', expr[i:])
        if m:
            tok = m.group(0); up=tok.upper()
            tokens.append(up if up in ('AND','OR','NOT') else tok); i+=len(tok); continue
        m = re.match(r'[-+]?\d+(\.\d+)?', expr[i:])
        if m: tokens.append(m.group(0)); i+=len(m.group(0)); continue
        if c == ',': tokens.append(','); i+=1; continue
        raise ValueError(f"Unexpected char in predicate: {c!r}")
    return tokens

def _to_postfix(tokens: List[str]) -> List[str]:
    out: List[str] = []; stack: List[str] = []
    for t in tokens:
        if t == '(':
            stack.append(t)
        elif t == ')':
            while stack and stack[-1] != '(':
                out.append(stack.pop())
            if not stack: raise ValueError("Mismatched parentheses")
            stack.pop()
        elif t.upper() in OPERATORS:
            prec = OPERATORS[t.upper()]
            while stack and stack[-1].upper() in OPERATORS and OPERATORS[stack[-1].upper()] >= prec:
                out.append(stack.pop())
            stack.append(t.upper())
        else:
            out.append(t)
    while stack:
        if stack[-1] in '()': raise ValueError("Mismatched parentheses")
        out.append(stack.pop())
    return out

def _cast_literal(tok: str) -> Any:
    if len(tok)>=2 and tok[0]=='"' and tok[-1]=='"': return tok[1:-1]
    if re.fullmatch(r'[-+]?\d+', tok): return int(tok)
    if re.fullmatch(r'[-+]?\d*\.\d+', tok): return float(tok)
    return tok

def make_predicate(expr: str) -> Callable[[Dict[str, Any]], bool]:
    tokens = _pred_tokenize(expr)
    postfix = _to_postfix(tokens)
    def eval_row(row: Dict[str, Any]) -> bool:
        stack: List[Any] = []
        for t in postfix:
            if t.upper() in OPERATORS:
                if t.upper() == 'NOT':
                    a = stack.pop(); stack.append(not bool(a)); continue
                b = stack.pop(); a = stack.pop()
                if t == '=': stack.append(a == b); continue
                if t == '!=': stack.append(a != b); continue
                if t == '<': stack.append(a < b); continue
                if t == '<=': stack.append(a <= b); continue
                if t == '>': stack.append(a > b); continue
                if t == '>=': stack.append(a >= b); continue
                if t == 'AND': stack.append(bool(a) and bool(b)); continue
                if t == 'OR': stack.append(bool(a) or bool(b)); continue
                raise ValueError(f"Unknown operator {t}")
            else:
                if isinstance(t, str) and re.fullmatch(r'[A-Za-z_][A-Za-z0-9_\.]*', t) and t.upper() not in ('AND','OR','NOT'):
                    if t in row:
                        stack.append(row[t]); continue
                    # allow unqualified if unique
                    cand = [k for k in row if k.split('.')[-1] == t or k == t]
                    if len(cand) == 1:
                        stack.append(row[cand[0]]); continue
                stack.append(_cast_literal(t))
        if len(stack)!=1: raise ValueError("Invalid predicate evaluation")
        return bool(stack[0])
    return eval_row

def _qualify_row(row: Dict[str, Any], relname: str) -> Dict[str, Any]:
    return {f"{relname}.{k}": v for k,v in row.items()} | dict(row)

def _strip_qual_row(row: Dict[str, Any]) -> Dict[str, Any]:
    out = {}
    for k,v in row.items():
        base = k.split('.')[-1]
        if base not in out: out[base] = v
    return out

def select(rel: Relation, cond_str: str) -> Relation:
    pred = make_predicate(cond_str)
    rows = [ _strip_qual_row(r) for r in rel.rows if pred(_qualify_row(r, rel.name)) ]
    return Relation(name=f"σ({rel.name})", attrs=list(rel.attrs), rows=rows)

def project(rel: Relation, attrs: List[str]) -> Relation:
    normalized = []
    for a in attrs:
        if a in rel.attrs:
            normalized.append(a)
        else:
            cand = [c for c in rel.attrs if c.split('.')[-1] == a]
            if len(cand) == 1: normalized.append(cand[0])
            elif len(cand) > 1: raise ValueError(f"Projection '{a}' is ambiguous")
            else: raise ValueError(f"Projection attribute '{a}' not found")
    new_rows = [{a: row[a] for a in normalized} for row in rel.rows]
    return Relation(name=f"π({rel.name})", attrs=normalized, rows=new_rows)

def natural_join(a: Relation, b: Relation) -> Relation:
    common = [c for c in a.attrs if c in b.attrs]
    attrs = list(a.attrs) + [col for col in b.attrs if col not in a.attrs]
    rows = []
    for ra in a.rows:
        for rb in b.rows:
            if all(ra[c]==rb[c] for c in common):
                merged = dict(ra)
                for k,v in rb.items():
                    if k not in common:
                        merged[k] = v
                rows.append(merged)
    return Relation(name=f"({a.name})⋈({b.name})", attrs=attrs, rows=rows)

def theta_join(a: Relation, b: Relation, cond_str: str) -> Relation:
    # handle duplicates by qualifying b's duplicates
    attrs = list(a.attrs)
    b_dupes = set(a.attrs) & set(b.attrs)
    for col in b.attrs:
        if col in b_dupes:
            attrs.append(f"{b.name}.{col}")
        else:
            attrs.append(col)
    rows = []
    pred = make_predicate(cond_str)
    for ra in a.rows:
        qa = _qualify_row(ra, a.name)
        for rb in b.rows:
            qb = _qualify_row(rb, b.name)
            merged = dict(ra)
            for k,v in rb.items():
                if k in merged:
                    merged[f"{b.name}.{k}"] = v
                else:
                    merged[k] = v
            env = qa | qb | merged
            if pred(env):
                rows.append(merged)
    return Relation(name=f"({a.name})⋈θ({b.name})", attrs=attrs, rows=rows)

def _ensure_union_compatible(a: Relation, b: Relation):
    if a.attrs != b.attrs:
        raise ValueError(f"Union-compatibility required. Got {a.attrs} vs {b.attrs}")

def union(a: Relation, b: Relation) -> Relation:
    _ensure_union_compatible(a, b)
    seen = set(); rows=[]
    for r in a.rows + b.rows:
        key = tuple(r[c] for c in a.attrs)
        if key not in seen:
            seen.add(key); rows.append(dict(r))
    return Relation(name=f"({a.name})⋃({b.name})", attrs=list(a.attrs), rows=rows)

def intersect(a: Relation, b: Relation) -> Relation:
    _ensure_union_compatible(a, b)
    set_b = {tuple(r[c] for c in b.attrs) for r in b.rows}
    rows = [dict(r) for r in a.rows if tuple(r[c] for c in a.attrs) in set_b]
    return Relation(name=f"({a.name})∩({b.name})", attrs=list(a.attrs), rows=rows)

def difference(a: Relation, b: Relation) -> Relation:
    _ensure_union_compatible(a, b)
    set_b = {tuple(r[c] for c in b.attrs) for r in b.rows}
    rows = [dict(r) for r in a.rows if tuple(r[c] for c in a.attrs) not in set_b]
    return Relation(name=f"({a.name})−({b.name})", attrs=list(a.attrs), rows=rows)

def strip_outer_parens(s: str) -> str:
    s = s.strip()
    if not s or s[0] != '(' or s[-1] != ')': return s
    depth = 0
    for i,ch in enumerate(s):
        if ch=='(':
            depth += 1
        elif ch==')':
            depth -= 1
            if depth == 0 and i != len(s)-1:
                return s
    return s[1:-1].strip()

def find_top_level(s: str, targets: List[str]) -> Optional[Tuple[int,str]]:
    depth=0; i=0
    while i < len(s):
        ch=s[i]
        if ch=='(':
            depth+=1; i+=1; continue
        if ch==')':
            depth-=1; i+=1; continue
        if depth==0:
            for t in targets:
                if s.startswith(t, i):
                    return i, t
        i+=1
    return None

def parse_attr_list(s: str) -> List[str]:
    return [p.strip() for p in s.split(',') if p.strip()]

def split_top_level_comma_pair(s: str) -> Tuple[str,str]:
    depth=0
    for i,ch in enumerate(s):
        if ch=='(':
            depth+=1
        elif ch==')':
            depth-=1
        elif ch==',' and depth==0:
            return s[:i].strip(), s[i+1:].strip()
    raise ValueError("Expected two arguments separated by a comma")

def parse_query(q: str, rels: Dict[str, Relation]) -> Relation:
    q = q.strip()
    if re.fullmatch(r'[A-Za-z_][A-Za-z0-9_]*', q):
        if q not in rels: raise ValueError(f"Unknown relation: {q}")
        return rels[q]

    # Selection
    if q.startswith('σ') or q.lower().startswith('select'):
        if q.startswith('σ'):
            idx = q.find('(')
            if idx == -1: raise ValueError("Selection missing '('")
            cond = q[1:idx].strip()
            inner = strip_outer_parens(q[idx:])
            child = parse_query(inner, rels)
            return select(child, cond)
        else:
            m = re.match(r'select\s+(.*?)\s*\((.*)\)\s*$', q, flags=re.I|re.S)
            if not m: raise ValueError("Invalid select syntax. Use: select <cond> (<expr>)")
            cond = m.group(1).strip()
            inner = m.group(2).strip()
            child = parse_query(inner, rels)
            return select(child, cond)

    # Projection
    if q.startswith('π') or q.lower().startswith('project'):
        if q.startswith('π'):
            idx = q.find('(')
            if idx == -1: raise ValueError("Projection missing '('")
            attrs = q[1:idx].strip()
            inner = strip_outer_parens(q[idx:])
            child = parse_query(inner, rels)
            return project(child, parse_attr_list(attrs))
        else:
            m = re.match(r'project\s+(.*?)\s*\((.*)\)\s*$', q, flags=re.I|re.S)
            if not m: raise ValueError("Invalid project syntax. Use: project A, B (<expr>)")
            attrs = m.group(1).strip()
            inner = m.group(2).strip()
            child = parse_query(inner, rels)
            return project(child, parse_attr_list(attrs))

    # ASCII join: join(left, right) on cond?
    if q.lower().startswith('join'):
        m = re.match(r'join\s*\((.*)\)\s*(on\s+(.*))?$', q, flags=re.I|re.S)
        if not m: raise ValueError("Invalid join syntax. Use: join(left, right) on <cond>")
        inside, on_part = m.group(1), m.group(3)
        left, right = split_top_level_comma_pair(inside)
        L = parse_query(left, rels)
        R = parse_query(right, rels)
        if on_part and on_part.strip():
            return theta_join(L, R, on_part.strip())
        else:
            return natural_join(L, R)

    # Set ops (lowest precedence)
    for tok, func in [('⋃', union), ('∪', union), ('∩', intersect), ('−', difference), ('-', difference)]:
        found = find_top_level(q, [tok])
        if found:
            i,_ = found
            left = q[:i].strip(); right = q[i+len(tok):].strip()
            L = parse_query(strip_outer_parens(left), rels)
            R = parse_query(strip_outer_parens(right), rels)
            return func(L, R)

    # Infix join with optional subscript predicate
    
    found = find_top_level(q, ['⋈'])
    if found:
        i,_ = found
        # Support optional subscript predicate: ⋈_{cond}
        # Skip any spaces after operator
        k = i + 1
        while k < len(q) and q[k].isspace():
            k += 1
        cond = None
        if k+1 < len(q) and q[k] == '_' and q[k+1] == '{':
            # find matching }
            j = k + 2  # position after _{
            depth = 1
            t = j
            while t < len(q) and depth > 0:
                if q[t] == '{': depth += 1
                elif q[t] == '}': depth -= 1
                t += 1
            if depth != 0:
                raise ValueError("Unmatched { in join predicate")
            cond = q[j:t-1].strip()
            right = q[t:].strip()
            left = q[:i].strip()
        else:
            left = q[:i].strip()
            right = q[k:].strip()
        L = parse_query(strip_outer_parens(left), rels)
        R = parse_query(strip_outer_parens(right), rels)
        return theta_join(L, R, cond) if cond else natural_join(L, R)
    if q.startswith('(') and q.endswith(')'):
        return parse_query(strip_outer_parens(q), rels)

    raise ValueError(f"Could not parse query: {q}")

HELP = r"""
Commands:
  :load <path>   Load relations file.
  :show          Show loaded relations.
  :help          Help.
  :quit          Exit.

Paste a relations block and type END to parse it.
Queries:
  σAge > 30(Employees)
  πName(σAge > 30(Employees))
  select Age > 30 (Employees)
  project Name (select Age > 30 (Employees))
  (R) ⋈ (S)
  (R) ⋈_{R.id = S.id} (S)
  join(R, S) on R.id = S.id
  (A) ⋃ (B), (A) ∩ (B), (A) − (B)
"""

def run_repl():
    print("Relax-mini — Relational Algebra Runner (no pandas)")
    print("Type :help for commands.")
    rels: Dict[str, Relation] = {}
    buffer: List[str] = []
    while True:
        try:
            line = input("> ")
        except (EOFError, KeyboardInterrupt):
            print(); break
        if not line: continue
        if line.startswith(':'):
            cmd, *rest = line.split(maxsplit=1)
            arg = rest[0] if rest else ""
            if cmd == ':help':
                print(HELP)
            elif cmd == ':quit':
                break
            elif cmd == ':show':
                if not rels: print("(no relations)")
                else:
                    for r in rels.values():
                        print(r); print()
            elif cmd == ':load':
                if not arg: print("Usage: :load <path>"); continue
                try:
                    with open(arg,'r',encoding='utf-8') as f: text=f.read()
                    new = parse_relations(text)
                    if not new: print("No relations found.")
                    else:
                        rels.update(new); print(f"Loaded: {', '.join(new.keys())}")
                except Exception as e:
                    print(f"Load error: {e}")
            else:
                print("Unknown command. :help for help")
            continue
        if line.strip().upper() == 'END':
            text = "\n".join(buffer)
            try:
                new = parse_relations(text)
                if not new: print("No relations parsed.")
                else:
                    rels.update(new); print(f"Loaded: {', '.join(new.keys())}")
            except Exception as e:
                print(f"Parse error: {e}")
            buffer = []; continue
        if ('=' in line and '{' in line) or buffer:
            buffer.append(line); continue
        try:
            res = parse_query(line, rels)
            print(res)
        except Exception as e:
            print(f"Query error: {e}")

def main(argv: List[str]):
    if len(argv) == 1: run_repl(); return
    if argv[1] == '--run':
        if len(argv) < 4:
            print("Usage: relax_mini.py --run <relations.txt> <query>"); return
        rels = parse_relations(open(argv[2],'r',encoding='utf-8').read())
        query = " ".join(argv[3:])
        res = parse_query(query, rels)
        print(res); return
    if argv[1] == '--file':
        if len(argv) < 4:
            print("Usage: relax_mini.py --file <relations.txt> <queries.txt>"); return
        rels = parse_relations(open(argv[2],'r',encoding='utf-8').read())
        with open(argv[3],'r',encoding='utf-8') as f:
            for line in f:
                line=line.strip()
                if not line or line.startswith('#'): continue
                print("QUERY:", line)
                res = parse_query(line, rels)
                print(res); print("="*60)
        return
    print("Unknown mode. Use no args, --run, or --file.")

if __name__ == '__main__':
    main(sys.argv)
