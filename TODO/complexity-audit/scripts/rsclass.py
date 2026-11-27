"""Classify the lines of a Rust source file.

classify(text) -> list of LineInfo, one per line, each with
  kind   : 'blank' | 'comment' | 'doc' | 'code'
           'code'    : at least one non-comment token starts on or spans the line
                       (lines inside a multi-line string literal count as code);
           'doc'     : only doc comments (///, //!, /** */, /*! */) touch it;
           'comment' : only other comments touch it;
           'blank'   : nothing but whitespace.
  test   : True if the line lies inside an item marked #[cfg(test)]
           (or cfg(all(test, ..)) etc., but not cfg(not(test))) or #[test].
           The item runs from its first attribute to its closing '}' or ';'.
  tokens : the number of non-comment tokens that start on the line.
           Tokens: identifiers/keywords, literals (a whole string literal is
           one token), lifetimes, and punctuation, where the multi-character
           operators :: -> => == != <= >= && || += -= *= /= %= ^= &= |=
           <<= >>= << >> .. ..= ... count as one token each.

Imprecision: macro bodies are tokenised like any code; a '<<'/'>>'
inside generics counts as one token rather than two (no effect on line
kinds). The tokenizer is lexical, not a parser.
"""
import re
from dataclasses import dataclass

TOKEN_RE = re.compile(r"""
   (?P<ws>\s+)
 | (?P<lcom>//[^\n]*)
 | (?P<bcom_start>/\*)
 | (?P<rawstr>b?r(?P<hashes>\#*)")
 | (?P<str>b?"(?:[^"\\]|\\.)*")
 | (?P<char>b?'(?:[^'\\\n]|\\u\{[0-9a-fA-F_]+\}|\\x[0-9a-fA-F]{2}|\\.)')
 | (?P<lifetime>'[A-Za-z_][A-Za-z0-9_]*)
 | (?P<ident>r\#[A-Za-z_][A-Za-z0-9_]*|[A-Za-z_][A-Za-z0-9_]*)
 | (?P<num>[0-9][0-9A-Za-z_]*(?:\.[0-9][0-9A-Za-z_]*)?)
 | (?P<punct><<=|>>=|\.\.=|\.\.\.|::|->|=>|==|!=|<=|>=|&&|\|\||\+=|-=|\*=|/=|%=|\^=|&=|\|=|<<|>>|\.\.|[^\s])
""", re.VERBOSE | re.DOTALL)


@dataclass
class LineInfo:
  kind: str
  test: bool
  tokens: int


def _lex(text):
  """Yield (type, start_offset, end_offset, value)."""
  i = 0
  n = len(text)
  while i < n:
    m = TOKEN_RE.match(text, i)
    if m is None:  # should not happen; skip a char
      i += 1
      continue
    t = m.lastgroup
    if t == 'hashes':
      t = 'rawstr'
    if t == 'ws':
      i = m.end()
      continue
    if t == 'bcom_start':
      depth = 1
      j = i + 2
      while j < n and depth > 0:
        if text.startswith('/*', j):
          depth += 1
          j += 2
        elif text.startswith('*/', j):
          depth -= 1
          j += 2
        else:
          j += 1
      body = text[i:j]
      doc = (body.startswith('/**') and not body.startswith('/***')
             and body != '/**/') or body.startswith('/*!')
      yield ('doc' if doc else 'comment', i, j, body)
      i = j
      continue
    if t == 'lcom':
      v = m.group(0)
      doc = (v.startswith('///') and not v.startswith('////')) or v.startswith('//!')
      yield ('doc' if doc else 'comment', i, m.end(), v)
      i = m.end()
      continue
    if t == 'rawstr':
      hashes = m.group('hashes')
      close = '"' + hashes
      j = text.find(close, m.end())
      j = n if j < 0 else j + len(close)
      yield ('lit', i, j, text[i:j])
      i = j
      continue
    if t in ('str', 'char', 'num'):
      yield ('lit', i, m.end(), m.group(0))
    elif t == 'lifetime':
      yield ('lifetime', i, m.end(), m.group(0))
    elif t == 'ident':
      yield ('ident', i, m.end(), m.group(0))
    else:
      yield ('punct', i, m.end(), m.group(0))
    i = m.end()


def _is_test_attr(attr_tokens):
  """attr_tokens: values inside #[ ... ]."""
  if attr_tokens == ['test']:
    return True
  if attr_tokens and attr_tokens[-1] == 'test' and len(attr_tokens) >= 3 \
     and attr_tokens[-2] == '::':  # tokio::test etc.
    return True
  if attr_tokens[:1] == ['cfg'] and 'test' in attr_tokens and 'not' not in attr_tokens:
    return True
  return False


def classify(text):
  if text and not text.endswith('\n'):
    text = text + '\n'
  line_starts = [0]
  for m in re.finditer('\n', text):
    line_starts.append(m.end())
  nlines = len(line_starts) - 1
  import bisect

  def line_of(off):
    return bisect.bisect_right(line_starts, off) - 1

  kinds = ['blank'] * nlines
  rank = {'blank': 0, 'comment': 1, 'doc': 2, 'code': 3}
  tokens = [0] * nlines
  code_toks = []  # (value, start_line, end_line)
  for typ, s, e, v in _lex(text):
    l0 = line_of(s)
    l1 = line_of(max(s, e - 1))
    k = typ if typ in ('doc', 'comment') else 'code'
    for l in range(l0, min(l1, nlines - 1) + 1):
      if rank[k] > rank[kinds[l]]:
        kinds[l] = k
    if k == 'code':
      tokens[l0] += 1
      code_toks.append((v, l0, l1))
  test = [False] * nlines
  # find test attributes and mark their items
  i = 0
  N = len(code_toks)
  while i < N:
    v = code_toks[i][0]
    if v == '#' and i + 1 < N and code_toks[i + 1][0] == '[':
      # collect attribute
      j = i + 2
      depth = 1
      vals = []
      while j < N and depth > 0:
        tv = code_toks[j][0]
        if tv == '[':
          depth += 1
        elif tv == ']':
          depth -= 1
          if depth == 0:
            break
        vals.append(tv)
        j += 1
      if _is_test_attr(vals):
        start_line = code_toks[i][1]
        # find end of item: first ';' or '{' at depth 0 after attrs
        k = j + 1
        pdepth = 0
        end_line = None
        while k < N:
          tv = code_toks[k][0]
          if tv in ('(', '['):
            pdepth += 1
          elif tv in (')', ']'):
            pdepth -= 1
          elif pdepth == 0 and tv == ';':
            end_line = code_toks[k][2]
            break
          elif pdepth == 0 and tv == '{':
            bd = 1
            k += 1
            while k < N and bd > 0:
              tv2 = code_toks[k][0]
              if tv2 == '{':
                bd += 1
              elif tv2 == '}':
                bd -= 1
              k += 1
            end_line = code_toks[k - 1][2]
            break
          k += 1
        if end_line is None:
          end_line = nlines - 1
        for l in range(start_line, end_line + 1):
          test[l] = True
        # continue after the item
        while i < N and code_toks[i][1] <= end_line:
          i += 1
        continue
      i = j + 1
      continue
    i += 1
  return [LineInfo(kinds[l], test[l], tokens[l]) for l in range(nlines)]


def summarize(text):
  """Return dict of counts: {prod,test} x {code,comment,doc,blank,tokens}."""
  out = {}
  for side in ('prod', 'test'):
    for k in ('code', 'comment', 'doc', 'blank', 'tokens'):
      out[f'{side}_{k}'] = 0
  for li in classify(text):
    side = 'test' if li.test else 'prod'
    out[f'{side}_{li.kind}'] += 1
    out[f'{side}_tokens'] += li.tokens
  return out


if __name__ == '__main__':
  import sys
  for p in sys.argv[1:]:
    with open(p, encoding='utf-8', errors='replace') as f:
      print(p, summarize(f.read()))
