"""Tables for the report from csv/daily.csv.
Usage: python3 summarize_daily.py csv/daily.csv FIRST_DATE > csv/daily_summary.csv
Per day and group: total lines; for .rs, prod code/comment+doc/blank, test
(cfg(test) items) and support (test_utils*, metadata_canon.rs) lines, and
prod tokens; for other files, code/comment/blank by line-comment prefix and
prose lines (.org/.md/.txt).
"""
import csv, sys
rows = list(csv.DictReader(open(sys.argv[1])))
first = sys.argv[2]
w = csv.writer(sys.stdout)
w.writerow(['date', 'commit', 'group', 'total', 'prod_code', 'prod_comment_doc', 'prod_blank', 'prod_total',
            'test_in_server', 'support', 'prod_tokens', 'other_code', 'other_comment', 'other_blank', 'prose', 'other'])
for r in rows:
  if r['date'] < first: continue
  i = {k: int(v) for k, v in r.items() if k not in ('date', 'commit', 'group')}
  prod = i['prod_code'] + i['prod_comment'] + i['prod_doc'] + i['prod_blank']
  test = i['test_code'] + i['test_comment'] + i['test_doc'] + i['test_blank']
  sup = i['support_code'] + i['support_comment'] + i['support_doc'] + i['support_blank']
  oth = i['other_code'] + i['other_comment'] + i['other_blank']
  total = prod + test + sup + oth + i['prose'] + i['prose_blank'] + i['other']
  w.writerow([r['date'], r['commit'], r['group'], total, i['prod_code'], i['prod_comment'] + i['prod_doc'],
              i['prod_blank'], prod, test, sup, i['prod_tokens'], i['other_code'], i['other_comment'],
              i['other_blank'], i['prose'] + i['prose_blank'], i['other']])
