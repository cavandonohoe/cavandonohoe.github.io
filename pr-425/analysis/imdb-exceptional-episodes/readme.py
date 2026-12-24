"""Write the README's snapshot tables from a validated results directory."""
import argparse
import csv
import datetime
import json
import pathlib
import re

ROOT = pathlib.Path(__file__).resolve().parent
BEGIN, END = '<!-- BEGIN SNAPSHOT TABLES -->', '<!-- END SNAPSHOT TABLES -->'
THRESHOLDS = (1000, 5000, 10000)
PRIMARY = 5000


def read_csv(path):
    with path.open(newline='', encoding='utf-8') as stream:
        return list(csv.DictReader(stream))


def pct(part, whole):
    return f'{100 * part / whole:.2f}%' if whole else 'NA'


def render(results):
    """Return the markdown block that sits between the README markers."""
    manifest = json.loads((results / 'manifest.json').read_text())
    stamp = manifest.get('analyzed_utc') or manifest['retrieved_utc']
    day = datetime.datetime.fromisoformat(stamp).date()
    types = manifest.get('eligible_title_types', {})
    series = read_csv(results / 'eligible_series.csv')
    summary = {(r['cohort'], int(r['episode_vote_threshold'])): r
               for r in read_csv(results / 'cohort_summary.csv')}

    def cell(cohort, cutoff, field):
        return int(summary[cohort, cutoff][field])

    total = len(series)
    lines = [
        f'_Snapshot: {day.day} {day:%B %Y} (UTC). Updated automatically by the weekly refresh._',
        '',
        f'**{total:,} shows** are eligible: {types.get("tvSeries", 0):,} TV series and '
        f'{types.get("tvMiniSeries", 0):,} miniseries.',
        '',
        f'| Episode votes | Qualifying shows | Share of {total:,} | Exceptional episodes |',
        '|---|---:|---:|---:|',
    ]
    for cutoff in THRESHOLDS:
        shows = cell('broader_eligible', cutoff, 'shows_with_exceptional_episodes')
        row = [f'≥{cutoff:,}', f'{shows:,}', pct(shows, total),
               f'{cell("broader_eligible", cutoff, "exceptional_episodes"):,}']
        if cutoff == PRIMARY:
            row = [f'**{row[0]} (primary)**'] + [f'**{v}**' for v in row[1:]]
        lines.append('| ' + ' | '.join(row) + ' |')

    saved_all = cell('saved_cohort_all', PRIMARY, 'cohort_shows')
    saved = cell('saved_cohort_eligible', PRIMARY, 'cohort_shows')
    outside = cell('outside_saved_cohort', PRIMARY, 'cohort_shows')
    lines += [
        '',
        '### Saved cohort comparison',
        '',
        f'The saved CSV has {saved_all:,} distinct show IDs; {saved:,} meet the series-vote cutoff.',
        '',
        f'| Episode votes | Saved cohort: all {saved_all:,}, shows / episodes '
        f'| Saved cohort: {saved:,} eligible, shows / episodes '
        f'| Outside saved cohort: {outside:,} eligible, shows / episodes |',
        '|---|---:|---:|---:|',
    ]
    for cutoff in THRESHOLDS:
        pairs = [f'{cell(c, cutoff, "shows_with_exceptional_episodes"):,} / '
                 f'{cell(c, cutoff, "exceptional_episodes"):,}'
                 for c in ('saved_cohort_all', 'saved_cohort_eligible', 'outside_saved_cohort')]
        lines.append(f'| ≥{cutoff:,} | ' + ' | '.join(pairs) + ' |')

    in_shows = cell('saved_cohort_eligible', PRIMARY, 'shows_with_exceptional_episodes')
    out_shows = cell('outside_saved_cohort', PRIMARY, 'shows_with_exceptional_episodes')
    out_eps = cell('outside_saved_cohort', PRIMARY, 'exceptional_episodes')
    all_shows = cell('broader_eligible', PRIMARY, 'shows_with_exceptional_episodes')
    all_eps = cell('broader_eligible', PRIMARY, 'exceptional_episodes')
    lines += [
        '',
        f'At the primary threshold, {in_shows:,}/{saved:,} saved eligible shows '
        f'({pct(in_shows, saved)}) have exceptional episodes, versus {out_shows:,}/{outside:,} '
        f'({pct(out_shows, outside)}) outside it. A saved-cohort-only analysis would omit '
        f'{out_shows:,} of the {all_shows:,} qualifying shows and {out_eps:,} of the '
        f'{all_eps:,} exceptional episodes.',
    ]

    key = f'exceptional_{PRIMARY}'
    ranked = sorted((s for s in series if int(s[key]) > 0),
                    key=lambda s: (-int(s[key]), s['series_title']))
    lines += ['', '### Leading shows (primary episode count)', '',
              '| Show | Exceptional episodes |', '|---|---:|']
    lines += [f'| {s["series_title"]} | {int(s[key]):,} |' for s in ranked[:10]]
    examples = [s['series_title'] for s in ranked if s['saved_cohort'] == 'False'][:8]
    if examples:
        lines += ['', 'Examples outside the saved cohort: ' + ', '.join(examples) + '.']
    return '\n'.join(lines)


def update(readme, results):
    """Rewrite the marked block in place. Returns True if the file changed."""
    text = readme.read_text(encoding='utf-8')
    pattern = re.compile(re.escape(BEGIN) + r'.*?' + re.escape(END), re.S)
    if not pattern.search(text):
        raise ValueError(f'README is missing the {BEGIN} / {END} markers')
    new = pattern.sub(lambda _: f'{BEGIN}\n{render(results)}\n{END}', text, count=1)
    if new != text:
        readme.write_text(new, encoding='utf-8')
    return new != text


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--results', type=pathlib.Path, default=ROOT / 'results')
    parser.add_argument('--readme', type=pathlib.Path, default=ROOT / 'README.md')
    args = parser.parse_args()
    print('README updated' if update(args.readme, args.results) else 'README already current')


if __name__ == '__main__':
    main()
