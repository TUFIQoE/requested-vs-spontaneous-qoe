"""Build clean phase-1 / phase-2 tables and a participant table from sessions.csv + feedback.csv.
Run after 01_extract.py:  python3 02_build_phases.py
Decisions (documented in README.md):
 * phase 1 = 'NN_vmafXX_*' sessions; phase 2 = 'NNN_vmafXX_*' sessions watched before 2022-08-01
   (the same 045-060 files were shown again in Oct-Nov 2022 in another study block -> excluded).
 * one session per user and day (first one kept).
 * cohort: 'early' started 2022-04-23 (phase 1 Apr 23-May 19, phase 2 May 20-Jun 18),
           'main'  started 2022-05-23 (phase 1 May 23-Jun 21, phase 2 Jun 22-Jul 21).
 * main cohort split: 'A' = 9 users who received phase-1 videos of days 15-16 (Jun 6-7, after the
   server failure) WITH the interest+quality questions; 'B' = 19 users who skipped days 15-16.
 * quality reports in phase 1 = in-app messages classified manually (list QUALITY_REPORTS below).
"""
import pandas as pd
s = pd.read_csv('sessions.csv'); f = pd.read_csv('feedback.csv')
for d in (s, f):
    d['dt'] = pd.to_datetime(d.date, utc=True, format='ISO8601').dt.tz_convert('Europe/Warsaw')

p1 = s[s.phase == 1].sort_values('dt').drop_duplicates(['user', 'day'])
p2 = s[(s.phase == 2) & (s.dt < pd.Timestamp('2022-08-01', tz='Europe/Warsaw'))] \
        .sort_values('dt').drop_duplicates(['user', 'day'])

first = p1.groupby('user').dt.min()
cohort = (first < pd.Timestamp('2022-05-15', tz='Europe/Warsaw')).map({True: 'early', False: 'main'})
asked_p1 = set(p1.loc[p1.quality_q2.notna(), 'user'])

# phase-1 in-app messages that are about picture/audio quality of the trailer (manual coding)
qmask = f.comment.str.contains('jakoś|jakość|piksel|rozmazan|ostre', case=False, regex=True) \
        & ~f.comment.str.contains('Brak filmu|nie ma filmu|jakbym go obejrzała', case=False, regex=True)
fq = f[qmask & (f.phase == 1)].copy()

# real (measured) VMAF of phase-1 files (values used in Table 1 of the manuscript)
_v = pd.read_csv('vmaf_phase1_measured.csv')  # copied from OSF 'vmaf_per_frame/1st_phase/vmafs_1.csv'
REAL_P1 = dict(zip(_v.current_vmaf.where(_v.current_vmaf < 99, 100), _v.vmaf.round(0)))
REAL_P1[100] = 100
fq['vmaf_real'] = fq.vmaf_nominal.map(REAL_P1)

g = fq.sort_values('dt').groupby('user')
part = pd.DataFrame({'cohort': cohort})
part['group'] = [('A' if u in asked_p1 else 'B') if c == 'main' else 'early' for u, c in zip(part.index, part.cohort)]
part['asked_quality_in_phase1'] = part.index.isin(asked_p1)
part['os'] = s.drop_duplicates('user').set_index('user').os
part['n_phase1_sessions'] = p1.groupby('user').size()
part['n_phase2_ratings'] = p2.groupby('user').quality_q2.count()
part['quality_reporter_p1'] = part.index.isin(fq.user)
part['n_quality_reports_p1'] = g.size()
part['first_report_day'] = g.day.first()
part['first_report_vmaf_nominal'] = g.vmaf_nominal.first()
part['first_report_vmaf_real'] = g.vmaf_real.first()
part['first_report_text'] = g.comment.first()
# degradation stopped after report? (VMAF back to 100 later in phase 1)
after = p1.merge(part[['first_report_day']], left_on='user', right_index=True)
after = after[after.day > after.first_report_day]
part['vmaf100_after_report'] = after.groupby('user').vmaf_nominal.apply(lambda v: (v == 100).any())

p1.drop(columns=['dt']).to_csv('phase1_sessions.csv', index=False)
p2.drop(columns=['dt']).to_csv('phase2_sessions.csv', index=False)
fq.drop(columns=['dt']).to_csv('phase1_quality_reports.csv', index=False)
part.reset_index(names='user').to_csv('participants.csv', index=False)
print(part.drop(columns='first_report_text').to_string())
print(len(p1), 'phase-1 sessions;', len(p2), 'phase-2 sessions;', len(fq), 'phase-1 quality reports')
