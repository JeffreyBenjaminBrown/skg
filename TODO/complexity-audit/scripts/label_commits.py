"""Label each in-scope commit with its plan, its phase of work, and the basis.

Usage (from the repo root, read-only git):
  python3 TODO/complexity-audit/scripts/label_commits.py

Reads   TODO/complexity-audit/csv/commits.csv
        TODO/complexity-audit/csv/commit_label_overrides.csv
Writes  TODO/complexity-audit/csv/commit_labels.csv
        (commit,date,plan,phase,basis,server_net,subject)

Scope: date >= 2026-09-18 and a nonzero server net delta (sum of the
d_{prod,test,support}_{code,comment,doc,blank} columns), merges included.

Evidence gathered per commit from git (never the work tree):
  - subject and body of the commit message;
  - the TODO/<plan>/ directories the commit touches (first-parent diff);
  - the TODO/ plan files at END that cite the commit's hash (the
    progress records list commits by 8-10 hex digits).
Plan: the first matching rule of PLAN_RULES wins; its basis is recorded.
Phase: the first matching rule of PHASE_RULES wins (rules may test the
plan); merges are always 'merge'.
Then the overrides file replaces plan/phase/basis for the commits it
names (an empty field there keeps the rule's value).

Phases: build, repair, simplify, rename-docs, tests, merge, other.
'other' here is mostly behaviour-preserving restructuring that neither
removes nor consolidates code (a file split, a long function given
named stages), plus dependency upgrades.
"""
import csv
import os
import re
import subprocess
import sys
from collections import defaultdict

END = 'e72bc0752'
SINCE = '2026-09-18'
HERE = os.path.dirname(os.path.abspath(__file__))
CSV = os.path.join(HERE, '..', 'csv')
DCOLS = [f'd_{a}_{b}' for a in ('prod', 'test', 'support')
         for b in ('code', 'comment', 'doc', 'blank')]


def git(*args):
    return subprocess.run(['git', *args], capture_output=True, text=True,
                          check=True).stdout


# ---------------------------------------------------------------- evidence

def todo_dirs_touched(h, is_merge):
    """TODO/<plan> (or DONE/<plan>, or a top-level TODO/*.org) touched by
    the commit against its first parent."""
    out = git('diff', '--name-only', f'{h}^1', h, '--', 'TODO')
    dirs = set()
    for p in out.split():
        parts = p.split('/')
        if len(parts) == 2:
            dirs.add('TOP:' + parts[1])
        elif parts[1] == 'DONE' and len(parts) > 3:
            dirs.add('DONE/' + parts[2])
        else:
            dirs.add(parts[1])
    return dirs


def body_refs(msg):
    refs = set()
    for m in re.finditer(r'TODO/(DONE/)?([A-Za-z0-9_.-]+)', msg):
        refs.add(('DONE/' if m.group(1) else '') + m.group(2))
    return refs


def progress_refs(hashes):
    """Plans whose files at END cite a commit by a 7-12 hex prefix."""
    out = git('grep', '-o', '-E', r'\b[0-9a-f]{7,12}\b', END, '--', 'TODO')
    by_prefix = defaultdict(set)
    for line in out.splitlines():
        _, path, tok = line.split(':', 2)
        parts = path.split('/')
        if len(parts) < 3:
            continue
        plan = 'DONE/' + parts[2] if parts[1] == 'DONE' else parts[1]
        by_prefix[tok].add(plan)
    refs = {}
    for h in hashes:
        s = set()
        for n in range(7, 11):
            s |= by_prefix.get(h[:n], set())
        refs[h] = s
    return refs


# ---------------------------------------------------------------- plans

# Names a plan directory goes by in evidence -> the plan slug.
ALIAS = {
    'User-Claude': 'team-ed', 'team': 'team-ed',
    'DONE/herald-colors': 'herald-colors',
    'DONE/homogenize-language': 'homogenize-language',
    'DONE/write-protected-repeats': 'write-protected-repeats',
    'DONE/one-hop-collateral-neighborhood': 'one-hop-collateral-neighborhood',
}
# Evidence that names no plan of the commit (shared notes, surveys).
IGNORED = {'problems.org', 'DONE', 'TOP:problems.org', 'simplify',
           'wishes-triage', 'DONE/problems.org', 'repo-move-graph-logic',
           'TOP:delete-this-code-rewriting-tests.org'}


def plan_from(evidence):
    """The one plan the evidence names, or None."""
    plans = {ALIAS.get(e, e) for e in evidence if e not in IGNORED
             and not e.startswith('TOP:')}
    return plans.pop() if len(plans) == 1 else None


def S(rx):
    r = re.compile(rx)
    return lambda c: bool(r.search(c['subject']))


def D(lo, hi, rx=None):
    r = re.compile(rx) if rx else None
    return lambda c: lo <= c['day'] <= hi and (r is None or bool(r.search(c['subject'])))


# (plan, basis, predicate); the first match wins.  A plan of None means
# "take the plan the evidence names" (body refs, files, progress).
PLAN_RULES = [
    # --- the subject names the plan
    ('every-mirror', 'subject', S(r'^every-mirror')),
    ('flat-fork-view', 'subject', S(r'^flat-fork-view')),
    ('forks-follow-text', 'subject', S(r'^forks-follow-text')),
    ('simplify-refresh', 'subject', S(r'TODO/simplify-refresh/')),
    ('dependency-upgrade', 'subject', S(r'TODO/dependency-upgrade/')),
    ('total-diff-view', 'subject', S(r'TODO/total-diff-view/')),
    ('general-fast-diffView', 'subject', S(r'^plan 1_[123] slice')),
    ('merge-save-refused', 'subject', S(r'^plan 2_2, slice')),
    ('merge-save-refused', 'subject', S(r"plan 5's review")),
    ('search', 'judgement', D('2026-11-27', '2026-11-27',
                              r'^(Text search|Regex search|The search index|Search hits|'
                              r"The server's default text search|The default search|"
                              r'In the default search)')),
    ('heralds-nov', 'judgement',
     S(r'^(The server describes a headline.s heralds|Describe-heralds reads|'
       r'The in-sides of contains and hides|Heralds: )')),
    # --- the message body names one plan
    ('@body', 'subject', None),
    # --- the commit touches one plan's directory
    ('@files', 'files', None),
    # --- a plan's record cites the commit
    ('@progress', 'progress', None),
    # --- features and runs without a plan in the evidence
    ('search', 'judgement', D('2026-11-15', '2026-11-27',
                              r'^(Search|Text search|Regex search|The search index|'
                              r"The server's default text search|The default search|"
                              r'In the default search)')),
    ('noindex-and-boolprops', 'files', S(r'^Add node properties and search-matching')),
    ('override-views-sept', 'neighbours', D('2026-09-19', '2026-09-20',
                                            r'^(Quote whitespace|Convert same-save|Open directly|'
                                            r'Narrow default relationship|Replace override menus|'
                                            r'Make source sets)')),
    ('fork-fixes', 'judgement', D('2026-09-20', '2026-09-20', r'^(Rehome inherited|Replace newly forked)')),
    ('import-md-and-org', 'neighbours', D('2026-09-29', '2026-10-04',
                                          r'(?i)^import|on import|org-roam import|'
                                          r'literal(-| )text|link as an example|'
                                          r'literal Org text as an example everywhere')),
    ('export-to-org', 'judgement', D('2026-09-29', '2026-10-04', r'(?i)export')),
    ('search', 'judgement', S(r'^Every search ends with a search-enrichment')),
    ('team-ed', 'neighbours', D('2026-11-01', '2026-11-02')),
    ('merge-save-refused', 'neighbours', D('2026-11-05', '2026-11-06')),
    ('general-fast-diffView', 'neighbours', D('2026-11-12', '2026-11-12', r'readiness requests on new nodes')),
    ('override-perspectives', 'judgement',
     D('2026-11-12', '2026-11-15', r'(?i)overrid|perspective|a search run again follows|'
                                   r'drawn in place of the original')),
    ('diff-view-processed', 'judgement',
     D('2026-11-13', '2026-11-20', r'(?i)processed|stage-and-commit|stage and commit|'
                                   r'containers (folder|request)|'
                                   r"marks 'node', 'rel'|no other leaf records")),
    ('mailbox-and-hides', 'judgement',
     D('2026-11-14', '2026-11-21', r'(?i)unread list|receipt request|what it hides|'
                                   r'hides that member')),
    ('fork-attribution', 'judgement',
     D('2026-11-19', '2026-11-21', r'(?i)attribution|forked from|Home herald|'
                                   r'empty list as none|advice names a command')),
    ('import-md-and-org', 'judgement', D('2026-11-20', '2026-11-20', r'(?i)import|Org exporter')),
    ('export-obsidian', 'judgement', D('2026-11-21', '2026-11-21', r'(?i)obsidian|vault')),
    ('heralds-nov', 'judgement', D('2026-11-15', '2026-11-21', r'(?i)herald|req:fork')),
    ('every-mirror', 'neighbours',
     D('2026-11-22', '2026-11-22', r'containerward chain passes through mirrors|'
                                   r'forks folder under a write-protected')),
    ('refactor-for-dev', 'neighbours', D('2026-11-22', '2026-11-24')),
]


def plan_of(c):
    for plan, basis, pred in PLAN_RULES:
        if plan == '@body':
            p = plan_from(c['body_refs'])
        elif plan == '@files':
            p = plan_from(c['todo_dirs'])
        elif plan == '@progress':
            p = plan_from(c['prog_refs'])
        else:
            p = plan if pred(c) else None
        if p:
            return p, basis
    return 'misc-unplanned', 'judgement'


# ---------------------------------------------------------------- phases

REVIEW = (r'(?i)\breview\b|repaired|\bfix(es|ed)?\b(?!-)|findings|mended|'
          r'corrections (carried|from)|from the review|\bR\d to R\d')
RENAME_DOCS = (r'(?i)^Slice \d+ of \S+: (the )?(docs|the other docs|comments|names|'
               r'formatting|the formatting pass|wording|leftovers of the vocabulary|'
               r'no "|"[^"]+" (names|for|takes)|the clients say|the messages say|'
               r"the code cites|correct which readers|retire the stale|rename|"
               r'the retired words|no code says|the parser.s refusal says)|'
               r'module headers?|says? in its header|header lists|'
               r"maps every module|^Say \"|comments name|doc cites|doc sits|"
               r'comments and messages|the words for|named for what they are|'
               r'^Name three numbered|docs, record, DONE|wording and names|'
               r'retire the stale words|names that say|comments without decision|'
               r'comments that restate|cite docs|module comment|cite it\b|"[^"]+" for "|'
               r'"home skgrepo move" for|"pruned change view" for')
SIMPLIFY = (r"(?i)\bgoes\b(?! (into|with))|\bdead\b|^One |with one match|read one list|\bgone\b|\bgo\b(?! (in|out))|nothing (called|uses)|dead code|"
            r'\bone (function|helper|builder|accessor|copy|answer|fixpoint|sexp|tagged|'
            r"'profile_step'|save_and_rerender|rerender pass|rerender request|encoding|"
            r'pid_else|gnid-only|member-as-such|relation)\b|'
            r'by one function|through one function|by one helper|through one helper|'
            r'\bonce\b|not by hand|its copy|copies|shared|share |'
            r'replaces?\b|instead of two|defined once|written once|no positional|'
            r'say each thing once|restate|returns no|takes no|not a Result|'
            r'cannot fail|by .From.|stated once|lives? once|delete the dead|'
            r'drop the callers|alone$')
RESTRUCTURE = (r'(?i)own file|own files|one file per|is in |are in |lives in|live in|'
               r'are each read|has its own|have their own|named (function|step)|'
               r'functions of their own|function of its own|stages|split|'
               r'is from_text|is save/|are serve/|is .server/|are .server/|'
               r'its own function|gives aliases|two (named )?functions|'
               r'three (named )?functions|six named|in two|in three|module per|'
               r'moves? into|carries? (its|the) .*one|travel(s)? (together|as one)|'
               r'is a .MatchGroup|beside|under .refresh/.|in .refresh/|'
               r"'refresh/|in 'server/|in server/|types/viewnode")
RETIRE = r'(?i)\bretire the old|\bthe last traces of the old|the old walk (goes|loses)|retire the diff report'
TESTS_SUBJ = r"(?i)(^|: )(tests?:|the tests share|the tests' group|Test all|Unit tests|A test |Tests build|Verify |Cover |A shared-store sub-test)"

# simplify-refresh: the phase of each plan's slices, from the plans'
# headings (plan 03 renames; 04_1 rewrites the refresh; 06, 08 and 10
# were written from reviews: their early slices mend findings, the later
# ones tidy, test and document).  (plan, slice) or (plan, None).
SR_SLICES = {
    ('03', None): 'rename-docs',
    ('04_1', None): 'simplify', ('04_1', 12): 'rename-docs', ('04_1', 13): 'rename-docs',
    ('06', 0): 'repair', ('06', 1): 'repair', ('06', 2): 'rename-docs',
    ('06', 3): 'simplify', ('06', 5): 'tests', ('06', 6): 'simplify',
    ('06', 8): 'other', ('06', 9): 'repair', ('06', 10): 'rename-docs',
    ('08', 0): 'repair', ('08', 1): 'repair', ('08', 2): 'repair', ('08', 3): 'repair',
    ('08', 6): 'simplify', ('08', 7): 'tests', ('08', 8): 'simplify', ('08', 10): 'rename-docs',
    ('10', 0): 'repair', ('10', 1): 'repair', ('10', 2): 'repair', ('10', 3): 'simplify',
    ('10', 4): 'simplify', ('10', 5): 'simplify', ('10', 6): 'rename-docs',
}
SR_STRONG_SIMPLIFY = (r"(?i)\bgoes\b|\bgone\b|dead code|reports no|\bone (gnid-only|answer|helper)|"
                      r"\breplaces\b|by the ID rule|two questions")

# Default phase of a plan when no keyword decides.
PLAN_DEFAULT = {
    'refactor-for-dev': 'other',
    'homogenize-language': 'rename-docs',
    'dependency-upgrade': 'other',
}


def phase_of(c, plan):
    # Keywords are read with the plan file's path taken out, so that
    # '4_plan-fixes.org' does not read as a fix.
    s = re.sub(r'TODO/[^\s:,]+', 'PLAN', c['subject'])
    if c['is_merge']:
        return 'merge'
    if plan in ('refactor-for-dev',):
        if re.search(RENAME_DOCS, s):
            return 'rename-docs'
        if c['prod_zero'] or re.search(TESTS_SUBJ, s):
            return 'tests'
        if re.search(SIMPLIFY, s):
            return 'simplify'
        return 'other'
    if plan in PLAN_DEFAULT and plan != 'refactor-for-dev':
        return PLAN_DEFAULT[plan]
    if re.search(RENAME_DOCS, s) and not re.search(r'(?i)\bfix|mended|repaired', s):
        return 'rename-docs'
    if re.search(REVIEW, s):
        return 'repair'
    if plan == 'merge-save-refused' and c['day'] == '2026-11-06':
        return 'repair'   # plans 4 and 5, both written from reviews
    if re.search(TESTS_SUBJ, s) or c['prod_zero']:
        return 'tests'
    if plan == 'simplify-refresh':
        m = re.search(r'Slice (\d+) of TODO/simplify-refresh/(\d+(_1)?)_', c['subject'])
        k, n = (int(m.group(1)), m.group(2)) if m else (0, '')
        ph = SR_SLICES.get((n, k), SR_SLICES.get((n, None), 'simplify'))
        if ph in ('repair', 'other') and re.search(SR_STRONG_SIMPLIFY, s):
            return 'simplify'
        return ph
    if plan == 'every-mirror' and re.search(r'plan 4 slice', s):
        return 'simplify'
    if plan == 'every-mirror' and re.search(r'^every-mirror: |plan 4: P\d', s):
        return 'repair'   # faults the plan-4 probes found (progress.org)
    if re.search(RETIRE, s):
        return 'simplify'
    if plan == 'total-diff-view':
        m = re.search(r'Slice (\d+) of TODO/total-diff-view/(\d+)_', c['subject'])
        k, n = (int(m.group(1)), int(m.group(2))) if m else (0, 0)
        if n == 2:
            return 'build'
        if n == 13:   # housekeeping and structure after the post-mortem
            if k <= 3:
                return 'rename-docs'
            if k <= 5:
                return 'simplify'
            if k in (10, 11):
                return 'other'
            if re.search(r'(?i)\bgoes\b|\bdead\b', s):
                return 'simplify'
            return 'repair'
        if re.search(SIMPLIFY, s):
            return 'simplify'
        return 'repair'   # plans 4 to 19 were written from reviews
    if re.search(r'(?i)\b(goes(?! into)|gone|nothing (called|uses)|dead)\b', s):
        return 'simplify'
    return 'build'


# ---------------------------------------------------------------- main

def main():
    rows = list(csv.DictReader(open(os.path.join(CSV, 'commits.csv'))))
    scope = []
    for r in rows:
        net = sum(int(r[k]) for k in DCOLS)
        if r['date'] >= SINCE and net != 0:
            scope.append((r, net))
    prog = progress_refs([r['commit'] for r, _ in scope])
    commits = []
    for r, net in scope:
        h = r['commit']
        msg = git('log', '-1', '--format=%B', h)
        body = msg.split('\n', 1)[1] if '\n' in msg else ''
        commits.append({
            'commit': h, 'date': r['date'], 'day': r['date'][:10],
            'subject': r['subject'], 'is_merge': r['is_merge'] == '1',
            'net': net,
            'prod_zero': all(int(r[f'd_prod_{b}']) == 0
                             for b in ('code', 'comment', 'doc', 'blank')),
            'body_refs': body_refs(body),
            'todo_dirs': todo_dirs_touched(h, r['is_merge'] == '1'),
            'prog_refs': prog[h],
        })
    overrides = {}
    opath = os.path.join(CSV, 'commit_label_overrides.csv')
    if os.path.exists(opath):
        for o in csv.DictReader(open(opath)):
            overrides[o['commit']] = o
    used = set()
    out = []
    for c in commits:
        plan, basis = plan_of(c)
        phase = phase_of(c, plan)
        if c['is_merge']:
            plan, basis = 'merge', 'judgement'
        o = overrides.get(c['commit'])
        if o:
            used.add(c['commit'])
            plan = o['plan'] or plan
            phase = o['phase'] or phase
            basis = o['basis'] or basis
        out.append((c['commit'], c['date'], plan, phase, basis, c['net'], c['subject']))
    unused = set(overrides) - used
    if unused:
        sys.exit(f'overrides name commits out of scope: {sorted(unused)}')
    with open(os.path.join(CSV, 'commit_labels.csv'), 'w', newline='') as f:
        w = csv.writer(f)
        w.writerow(['commit', 'date', 'plan', 'phase', 'basis', 'server_net', 'subject'])
        w.writerows(out)
    print(f'{len(out)} commits labelled', file=sys.stderr)


if __name__ == '__main__':
    main()
