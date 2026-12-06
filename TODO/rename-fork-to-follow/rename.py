#!/usr/bin/env python3
"""One-time rename (2026-12-06, Jeff's "say follow, not fork"): run from
the top of the code repository, on a clean tree.

Stage A: what was "following" a field (a note whose home lists title or
body under 'follows', reading that text through its fork chain) becomes
"echoing" (Jeff, "actually, let's use a longer phrase: 'echoes its
text'"): the .skg key 'follows' -> 'echoes', FollowedField ->
EchoedField, the view fact '(followed ...)' -> '(echoed ...)', and the
phrases that say it.

Stage B: fork -> follow, everywhere: forks -> follows (the .skg key and
the relation), forker -> follower, forkee -> followee, forked ->
followed, forking -> following; in prose a noun 'fork' (after a
determiner) -> 'follower', unless it modifies a following noun ('fork
chain' -> 'follow chain').

Files and paths are renamed by the same token rules. TODO/ (history),
data/, and the one-time tools of earlier migrations are left alone.
"""
import os, re, subprocess, sys

ROOT = os.getcwd()
SKIP_PREFIXES = ( 'TODO/', 'data/', 'tools/migrate-forks-2026-11/',
                  'tools/migrate-skg-keys-2026-10/', 'tools/migrate-follows-2026-12/' )
SKIP_FILES = { 'Cargo.lock', 'server/dbs/filesystem/retired_keys.rs' }
TEXT_EXT = ( '.rs', '.el', '.lua', '.py', '.sh', '.org', '.md', '.skg', '.toml',
             '.json', '.sexp', '.txt', '.yml', '.yaml', '.vim', '.html', '' )

# Tokens (or substrings of tokens) never touched.
PROTECT = [ 'rusty-fork', 'rusty_fork', 'migrate-forks-2026-11', 'FORKS_MIGRATION_TOOL',
            'marks_before_the_forks_migration', 'marks_after_the_forks_migration',
            'migrate-follows-2026-12' ]

# ---------------------------------------------------------------- stage A
# Identifiers holding 'follow' that are about echoing text.
A_TOKEN_KEYWORDS = re.compile(
  r'(field|text|title|body|holds|held|belowhome|below_home|key_follows|'
  r'following_?forks?|followingfork|placeholder|nfollows|skg-follows|no_follows|'
  r'follows_warnings|followedtextstep|following_?note|following_?home|'
  r'following_?occurrence|keeps_it_following|stays_following|saves_following|'
  r'stays_followed|which_fields_it_follows|holds_no_text_it_follows|the_follows_key|'
  r'malformed_follows|followed_in_graph|followed_at_home|with_field_followed|'
  r'title_given_what_it_follows|followed_form|followed_before|followed_after|'
  r'a_following_|_following_fork|seeded_from_the_graph_followed|followed_matches)', re.I)
A_TOKEN_EXCLUDE = { 'test-skg-goto-follows-a-link-whose-label-holds-a-bracket',
  'a_member_added_elsewhere_follows_the_kept_ones', 'a_member_added_elsewhere_follows_the_kept_ones_impl',
  'content_takes_the_goals_order_and_riders_stay_after_what_they_followed',
  'test-sexp-edit-herald-hints-follow-the-values', 'skg--follow-non-id-link',
  'org-github-links--follow-path', 'org-github-links-follow-at-point', 'follow_links',
  'follow-up', 'metadata_parts_following', 'following_part_heads', 'FOLLOWING_PART_HEADS',
  'as_if_following' }

def case_like (word, model):
  if model.isupper() and len(model) > 1: return word.upper()
  if model[:1].isupper(): return word[:1].upper() + word[1:]
  return word

A_WORDS = [ ('follows','echoes'), ('followed','echoed'), ('following','echoing'), ('follow','echo') ]
def a_in_token (tok):
  def sub (m):
    w = m.group(0)
    for old, new in A_WORDS:
      if w.lower() == old: return case_like(new, w)
    return w
  return re.sub(r'(?i)follow(?:s|ed|ing)?', sub, tok)

TOKEN = re.compile(r'[A-Za-z0-9_][A-Za-z0-9_-]*[A-Za-z0-9_]|[A-Za-z]')

def is_compound (tok):
  return ('_' in tok or '-' in tok or re.search(r'[a-z][A-Z]', tok) is not None
          or (tok.isupper() and len(tok) > 3 and 'FOLLOW' in tok and tok not in ('FOLLOWS','FOLLOWED','FOLLOWING','FOLLOW')))

A_PHRASES = [
  # the .skg key, as a key
  (re.compile(r'(?m)(?:(?<=\\n)|(?<=["\'=`])|^)follows:(?=\\n|["\'`]| \[|$)'), 'echoes:'),
  # the key and the view fact, quoted
  (re.compile(r'(?<=[\'"=`])follows(?=[\'"=`])'), 'echoes'),
  (re.compile(r'(?<=[\'"=`])followed(?=[\'"=`])'), 'echoed'),
  (re.compile(r'\(followed(?= (?:title|body|unreachable|\[|\{)|\))'), '(echoed'),
  (re.compile(r'\bfollowed (title|body|field|fields|text|titles|bodies)\b'), r'echoed \1'),
  (re.compile(r'\bFollowed (title|body|field|fields|text|titles|bodies)\b'), r'Echoed \1'),
  (re.compile(r'\bfollowing (fork|forks|home|homes|occurrence|occurrences|forkee)\b'), r'echoing \1'),
  (re.compile(r'\b(a|A|each|every|one|One|no) following (note|notes)\b'), r'\1 echoing \2'),
  (re.compile(r'\bFollowing (fork|forks|note|notes|home|occurrence)\b'), r'Echoing \1'),
  (re.compile(r"\b(follows|follow|followed|following) (its|their|the|a|one|that|this|each|both|either|no|any|his|her|your|my) ((?:first )?(?:forkee's|original's|forkees'|originals')? ?)(title|body|titles|bodies|text|texts|field|fields)\b"),
   lambda m: {'follows':'echoes','follow':'echo','followed':'echoed','following':'echoing'}[m.group(1)] + ' ' + m.group(2) + ' ' + m.group(3) + m.group(4)),
  (re.compile(r"\b(field|fields|title|body|text|titles|bodies) (a note|the note|this note|that note|each note|a section|the home|it|they|which it|that it|one) (follows|follow|followed)\b"),
   lambda m: m.group(1) + ' ' + m.group(2) + ' ' + {'follows':'echoes','follow':'echo','followed':'echoed'}[m.group(3)]),
  (re.compile(r'\b(follows|follow) (title|body|title and body|both|nothing|neither)\b'),
   lambda m: {'follows':'echoes','follow':'echo'}[m.group(1)] + ' ' + m.group(2)),
  (re.compile(r'\b(unfollowed|stops following|keeps following|still following|still follows)\b'),
   lambda m: {'unfollowed':'unechoed','stops following':'stops echoing','keeps following':'keeps echoing',
              'still following':'still echoing','still follows':'still echoes'}[m.group(1)]),
]

A_ARTICLES = re.compile(r'\b(a|A) (echo(?:ing|es|ed)?)\b')

CODE_EXT = ( '.rs', '.py', '.lua', '.el' )
A_CODE = [
  (re.compile(r'\bfollows(?=\s*:[\s\S]{0,80}?(?:FollowedField|EchoedField))'), 'echoes'),
  (re.compile(r'\bpub follows\b'), 'pub echoes'),
  (re.compile(r'(\.\s*)follows\b(?!\s*\()'), r'\1echoes'),
]
A_CODE_LINE = re.compile(r'FollowedField|followed_field|KEY_FOLLOWS|EchoedField|echoed_field')

def stage_a_code (text):
  for pat, rep in A_CODE:
    text = pat.sub(rep, text)
  return '\n'.join( re.sub(r'\bfollows\b', 'echoes', line) if A_CODE_LINE.search(line) else line
                    for line in text.split('\n') )

def stage_a (text):
  def tok_sub (m):
    t = m.group(0)
    if 'follow' not in t.lower() or not is_compound(t): return t
    if t in A_TOKEN_EXCLUDE: return t
    if any(p in t for p in PROTECT): return t
    if not A_TOKEN_KEYWORDS.search(t): return t
    return a_in_token(t)
  text = TOKEN.sub(tok_sub, text)
  for pat, rep in A_PHRASES:
    text = pat.sub(rep, text)
  return A_ARTICLES.sub(lambda m: ('an ' if m.group(1) == 'a' else 'An ') + m.group(2), text)

# ---------------------------------------------------------------- stage B
B_IN_TOKEN = [ ('forkees','followees'), ('forkee','followee'), ('forkers','followers'),
               ('forker','follower'), ('forking','following'), ('forked','followed'),
               ('forks','follows'), ('fork','follow') ]
def b_in_token (tok):
  def sub (m):
    w = m.group(0)
    for old, new in B_IN_TOKEN:
      if w.lower() == old:
        if w.isupper(): return new.upper()
        if w[:1].isupper(): return new[:1].upper() + new[1:]
        return new
    return w
  return re.sub(r'(?i)fork(?:ees?|ers?|ing|ed|s)?', sub, tok)

DETERMINERS = { 'a','an','the','its','his','her','their','your','my','our','each','every','one','two',
  'three','four','no','any','this','these','those','own','another','whose','his','new',
  'foreign','owned','existing','first','second','last','private','public','explicit','implicit','empty',
  'other','some','many','such','several','both','all','older','newer','same','deeper','nested','attributed',
  'echoing','stale','shallower','unattributed','single','only','earlier','later','direct','mutual' }
COMPOUND_NEXT = { 'folder','folders','chain','chains','confirmation','confirmations','operation','operations',
  'request','requests','gesture','gestures','record','records','step','steps','rule','rules','relation',
  'relations','relationship','relationships','partner','partners','view','views','buffer','buffers','list',
  'lists','key','keys','herald','heralds','id','ids','tree','trees','ring','graph','edge','edges','command',
  'commands','marker','markers','line','lines','member','members','birth','spec','specs','test','tests',
  'fixture','fixtures','case','cases','semantics','model','prediction','predictions','dedup','overlay',
  'repo','repos','skgrepo','skgrepos','source','target','targets','entry','entries','path','paths','floor',
  'attribution','clone','clones','time','approval','approvals','placeholder','prompt','handler','field','fields',
  'set','sets','map','depth','order','text','role','roles','walk','check','checks','direction','visibility',
  'feature','plan','slice','work','code','sexp','fact','facts','atom','atoms','sense','meaning','side','sides'}

STRICT_PREV = True   # False reproduces the first run, for the three-way merge
STRINGS_AS_PROSE = True

NOUN_NEXT = { 'are','were','have','had','can','could','may','might','must','should','would','will',
  'do','does','did','of','is','was' }

def b_prose_word (m, text):
  w = m.group(0); lw = w.lower()
  start, end = m.span()
  before = re.findall(r"[A-Za-z0-9_']+", text[max(0, start-40):start]) if STRICT_PREV else \
           re.findall(r"[A-Za-z']+", text[max(0, start-40):start])
  prev = before[-1].lower() if before else ''
  after = re.match(r"[ \t]*([A-Za-z']+)", text[end:end+40])
  nxt = after.group(1).lower() if after else ''
  simple = { 'forker':'follower','forkers':'followers','forkee':'followee','forkees':'followees',
             'forked':'followed','forking':'following' }
  if lw in simple: new = simple[lw]
  elif lw in ('fork','forks'):
    noun = prev in DETERMINERS or prev.endswith("'s") or prev in ('of',)
    if nxt in NOUN_NEXT: noun = True
    if nxt in COMPOUND_NEXT: noun = False
    if lw == 'fork': new = 'follower' if noun else 'follow'
    else: new = 'followers' if noun else 'follows'
  else: return w
  if w.isupper() and len(w) > 1: return new.upper()
  if w[:1].isupper(): return new[:1].upper() + new[1:]
  return new

COMMENT_START = { '.rs': re.compile(r'//'), '.lua': re.compile(r'--'), '.el': re.compile(r';'),
                  '.py': re.compile(r'#'), '.sh': re.compile(r'(?:^|\s)#') }

def b_simple_word (w):
  lw = w.lower()
  new = { 'fork':'follow','forks':'follows','forker':'follower','forkers':'followers','forkee':'followee',
          'forkees':'followees','forked':'followed','forking':'following' }.get(lw)
  if new is None: return w
  if w.isupper() and len(w) > 1: return new.upper()
  if w[:1].isupper(): return new[:1].upper() + new[1:]
  return new

def segments (text, ext):
  """TEXT cut into ('code', ...), ('prose', ...) pieces: comments and
  string literals are prose."""
  out = []; i = 0; n = len(text); start = 0
  def flush (upto, kind_of_next):
    nonlocal start
    if upto > start: out.append(('code', text[start:upto]))
    start = upto
  while i < n:
    c = text[i]
    end = None
    if ext == '.rs':
      if text.startswith('//', i): end = text.find('\n', i); end = n if end < 0 else end
      elif text.startswith('/*', i): end = text.find('*/', i); end = n if end < 0 else end + 2
      elif c == '"' or (c == 'r' and re.match(r'r#*"', text[i:]) and (i == 0 or not text[i-1].isalnum())):
        m = re.match(r'(r(#*))?"', text[i:])
        if m.group(1):
          close = '"' + m.group(2); end = text.find(close, i + len(m.group(0))); end = n if end < 0 else end + len(close)
        else:
          j = i + 1
          while j < n and text[j] != '"': j += 2 if text[j] == '\\' else 1
          end = min(j + 1, n)
      elif c == "'" and re.match(r"'(\\.|[^\\'])'", text[i:]): i += len(re.match(r"'(\\.|[^\\'])'", text[i:]).group(0)); continue
    elif ext == '.el':
      if c == '?' and i + 1 < n: i += 3 if text[i+1] == '\\' else 2; continue
      if c == ';': end = text.find('\n', i); end = n if end < 0 else end
      elif c == '"':
        j = i + 1
        while j < n and text[j] != '"': j += 2 if text[j] == '\\' else 1
        end = min(j + 1, n)
    elif ext == '.lua':
      if text.startswith('--', i):
        m = re.match(r'--\[(=*)\[', text[i:])
        if m: close = ']' + m.group(1) + ']'; end = text.find(close, i); end = n if end < 0 else end + len(close)
        else: end = text.find('\n', i); end = n if end < 0 else end
      elif re.match(r'\[(=*)\[', text[i:]):
        m = re.match(r'\[(=*)\[', text[i:]); close = ']' + m.group(1) + ']'
        end = text.find(close, i + 2); end = n if end < 0 else end + len(close)
      elif c in '"\'':
        j = i + 1
        while j < n and text[j] != c and text[j] != '\n': j += 2 if text[j] == '\\' else 1
        end = min(j + 1, n)
    elif ext == '.py':
      if c == '#': end = text.find('\n', i); end = n if end < 0 else end
      elif text.startswith('"""', i) or text.startswith("'''", i):
        q = text[i:i+3]; end = text.find(q, i + 3); end = n if end < 0 else end + 3
      elif c in '"\'':
        j = i + 1
        while j < n and text[j] != c and text[j] != '\n': j += 2 if text[j] == '\\' else 1
        end = min(j + 1, n)
    if end is None: i += 1; continue
    flush(i, 'prose'); out.append(('prose', text[i:end])); start = end; i = end
  flush(n, None)
  return out

def code_tok_sub (mm):
  t = mm.group(0)
  if 'fork' not in t.lower() or any(p in t for p in PROTECT): return t
  if is_compound(t) or not re.fullmatch(r'(?i)fork(ees?|ers?|ing|ed|s)?', t): return b_in_token(t)
  return b_simple_word(t)

def stage_b_code_strings (text, ext):
  return ''.join( TOKEN.sub(code_tok_sub, piece) if kind == 'code' else stage_b(piece)
                  for kind, piece in segments(text, ext) )

def stage_b_code (text, ext):
  """Code: a plain word outside a comment is an identifier, mapped as
  a verb; in a comment (or a docstring line of Elisp), as prose."""
  marker = COMMENT_START[ext]
  out = []
  for line in text.split('\n'):
    m = marker.search(line)
    code, comment = (line[:m.start()], line[m.start():]) if m else (line, '')
    def tok_sub (mm):
      t = mm.group(0)
      if 'fork' not in t.lower() or any(p in t for p in PROTECT): return t
      if is_compound(t) or not re.fullmatch(r'(?i)fork(ees?|ers?|ing|ed|s)?', t): return b_in_token(t)
      return b_simple_word(t)
    out.append(TOKEN.sub(tok_sub, code) + stage_b(comment))
  return '\n'.join(out)

def stage_b (text):
  def tok_sub (m):
    t = m.group(0)
    if 'fork' not in t.lower(): return t
    if any(p in t for p in PROTECT): return t
    if is_compound(t) or re.search(r'(?i)fork', t) and not re.fullmatch(r'(?i)fork(ees?|ers?|ing|ed|s)?', t):
      return b_in_token(t)
    return b_prose_word(m, text)
  return TOKEN.sub(tok_sub, text)

def protected_spans (text):
  return [ m.span() for p in PROTECT for m in re.finditer(re.escape(p), text) ]

def transform (text, code = False, skg_file = False):
  # Protected substrings are swapped out first.
  keep = {}
  for i, p in enumerate(PROTECT):
    marker = f'\x00P{i}\x00'
    if p in text: keep[marker] = p; text = text.replace(p, marker)
  if code: text = stage_a_code(text)
  text = stage_a(text)
  if code: text = stage_b_code_strings(text, code) if STRINGS_AS_PROSE else stage_b_code(text, code)
  else: text = stage_b(text)
  if skg_file:  # a key is never a noun: after '- a1', 'forks:' read as 'followers:'
    text = re.sub(r'(?m)^followers:', 'follows:', text)
  for marker, p in keep.items(): text = text.replace(marker, p)
  return text

def transform_path (path):
  parts = path.split('/')
  return '/'.join(transform(part) for part in parts)

def main ():
  files = subprocess.run(['git','ls-files'], capture_output=True, text=True).stdout.split('\n')
  files = [ f for f in files if f and not f.startswith(SKIP_PREFIXES) and f not in SKIP_FILES ]
  changed = 0
  for f in files:
    if not os.path.isfile(f): continue
    if os.path.splitext(f)[1] not in TEXT_EXT: continue
    try: text = open(f, encoding='utf-8').read()
    except UnicodeDecodeError: continue
    ext = os.path.splitext(f)[1]
    new = transform(text, ext if ext in CODE_EXT else False, ext == '.skg')
    if new != text:
      open(f, 'w', encoding='utf-8').write(new); changed += 1
  moved = 0
  for f in files:
    if not os.path.exists(f): continue
    nf = transform_path(f)
    if nf != f:
      os.makedirs(os.path.dirname(nf) or '.', exist_ok=True)
      subprocess.run(['git','mv','-k',f,nf], check=True); moved += 1
  print(f'rewrote {changed} files, moved {moved}')

if __name__ == '__main__':
  main()
