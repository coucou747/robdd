"""Persistent MCC queue and coverage, shared by the dispatcher and HTTP API."""

from collections import Counter
from contextlib import contextmanager
from datetime import datetime, timezone
from fractions import Fraction
import json
import sqlite3
from threading import Lock
from time import time_ns
from uuid import uuid4
from mcc_reference import check_references


OUTCOMES = ('success', 'timeout', 'memory', 'internal-fail', 'not-tested')
REPLAY_OUTCOMES = ('timeout', 'memory', 'internal-fail')
CATEGORIES = ('StateSpace', 'GlobalProperties', 'UpperBounds', 'Reachability', 'CTL', 'LTL')


def mcc_category(exam):
    if exam == 'StateSpace': return 'StateSpace'
    if exam in {'OneSafe', 'StableMarking', 'QuasiLiveness', 'Liveness'}: return 'GlobalProperties'
    if exam == 'UpperBounds': return 'UpperBounds'
    if exam.startswith('Reachability'): return 'Reachability'
    if exam.startswith('CTL'): return 'CTL'
    if exam.startswith('LTL'): return 'LTL'
    return None


def utcnow():
    return datetime.now(timezone.utc).isoformat(timespec='milliseconds')


class Store:
    def __init__(self, path, cases=(), scorecard=None, *, read_only=False):
        self.path = path
        self.scorecard = scorecard
        self.score_cache = None
        self.score_lock = Lock()
        self.read_only = read_only
        if read_only:
            return
        with self.connect() as db:
            db.execute('PRAGMA journal_mode = WAL')
            db.executescript("""
                CREATE TABLE IF NOT EXISTS cases (
                    instance TEXT NOT NULL, exam TEXT NOT NULL, position INTEGER NOT NULL,
                    available INTEGER NOT NULL DEFAULT 1, outcome TEXT,
                    background_outcome TEXT, background_last_run INTEGER,
                    has_reference INTEGER NOT NULL DEFAULT 0,
                    PRIMARY KEY (instance, exam)
                );
                CREATE TABLE IF NOT EXISTS jobs (
                    seq INTEGER PRIMARY KEY AUTOINCREMENT, id TEXT NOT NULL UNIQUE,
                    instance TEXT NOT NULL, exam TEXT NOT NULL, options TEXT NOT NULL,
                    source TEXT NOT NULL, state TEXT NOT NULL, attempts INTEGER NOT NULL DEFAULT 0,
                    queued_at TEXT NOT NULL, started_at TEXT, finished_at TEXT, result TEXT
                );
                CREATE INDEX IF NOT EXISTS jobs_queue ON jobs(state, source, seq);
                CREATE INDEX IF NOT EXISTS jobs_finished_pairs ON jobs(instance, exam, finished_at DESC, seq DESC)
                    WHERE state = 'finished';
                CREATE INDEX IF NOT EXISTS jobs_active_pairs ON jobs(instance, exam)
                    WHERE state IN ('queued', 'running');
                CREATE INDEX IF NOT EXISTS cases_background_queue
                    ON cases(available, background_last_run, position);
                CREATE UNIQUE INDEX IF NOT EXISTS background_active ON jobs(instance, exam)
                    WHERE source = 'background' AND state IN ('queued', 'running');
                CREATE TABLE IF NOT EXISTS notifications (
                    job_id TEXT PRIMARY KEY REFERENCES jobs(id)
                );
            """)
            if 'has_reference' not in {row['name'] for row in db.execute('PRAGMA table_info(cases)')}:
                db.execute('ALTER TABLE cases ADD COLUMN has_reference INTEGER NOT NULL DEFAULT 0')
            references = scorecard.has_reference if scorecard is not None else set()
            db.execute('UPDATE cases SET available = 0')
            db.executemany("""
                INSERT INTO cases (instance, exam, position, has_reference) VALUES (?, ?, ?, ?)
                ON CONFLICT(instance, exam) DO UPDATE
                SET position = excluded.position, available = 1, has_reference = excluded.has_reference
            """, ((c['instance'], c['exam'], i, (c['instance'], c['exam']) in references)
                  for i, c in enumerate(cases)))
            # Previously terminal attempts may have committed just before the service stopped.
            db.execute("UPDATE jobs SET state = 'queued', started_at = NULL WHERE state = 'running'")
            if self.scorecard is not None:
                self.recheck_successes(db)

    def recheck_successes(self, db):
        # A reference may have been added since an attempt was recorded.
        changed = set()
        for row in db.execute("""
            SELECT j.id, j.instance, j.exam, j.result FROM jobs j
            JOIN cases c USING(instance, exam)
            WHERE c.available = 1 AND j.state = 'finished'
              AND json_extract(j.result, '$.outcome') = 'success'
        """).fetchall():
            result = json.loads(row['result'])
            solver = result.get('solver', {})
            check_references(solver, self.scorecard.references)
            if solver.get('reference_disagreement'):
                result['outcome'] = 'internal-fail'
                db.execute("UPDATE jobs SET result = ? WHERE id = ?", (json.dumps(result), row['id']))
                changed.add((row['instance'], row['exam']))
        for instance, exam in changed:
            db.execute("""
                UPDATE cases AS c SET
                    outcome = (SELECT json_extract(j.result, '$.outcome') FROM jobs j
                        WHERE j.instance = c.instance AND j.exam = c.exam AND j.state = 'finished'
                        ORDER BY finished_at DESC, seq DESC LIMIT 1),
                    background_outcome = (SELECT json_extract(j.result, '$.outcome') FROM jobs j
                        WHERE j.instance = c.instance AND j.exam = c.exam
                          AND j.state = 'finished' AND j.source = 'background'
                        ORDER BY finished_at DESC, seq DESC LIMIT 1)
                WHERE instance = ? AND exam = ?
            """, (instance, exam))

    @contextmanager
    def connect(self):
        path = self.path.resolve().as_uri() + '?mode=ro' if self.read_only else self.path
        db = sqlite3.connect(path, timeout=5, uri=self.read_only)
        db.row_factory = sqlite3.Row
        db.execute('PRAGMA foreign_keys = ON')
        try:
            with db:
                yield db
        finally:
            db.close()

    @staticmethod
    def insert(db, instance, exam, options, source):
        job_id = str(uuid4())
        db.execute("""
            INSERT INTO jobs (id, instance, exam, options, source, state, queued_at)
            VALUES (?, ?, ?, ?, ?, 'queued', ?)
        """, (job_id, instance, exam, json.dumps(options), source, utcnow()))
        return job_id

    def submit(self, instance, exam, options):
        with self.connect() as db:
            return self.insert(db, instance, exam, options, 'api')

    def replay(self, outcome):
        with self.connect() as db:
            db.execute('BEGIN IMMEDIATE')
            # The dispatcher claims the newest manual job first.
            cases = db.execute("""
                SELECT c.instance, c.exam, EXISTS (
                    SELECT 1 FROM jobs j WHERE j.instance = c.instance AND j.exam = c.exam
                    AND j.state IN ('queued', 'running')
                ) AS active
                FROM cases c WHERE c.available = 1 AND c.outcome = ?
                ORDER BY c.has_reference, c.position DESC
            """, (outcome,)).fetchall()
            queued = 0
            for case in cases:
                if not case['active']:
                    self.insert(db, case['instance'], case['exam'], {'auto-strat': True}, 'api')
                    queued += 1
            return {'queued': queued, 'already_active': len(cases) - queued}

    def claim(self, *, forced_only=False):
        with self.connect() as db:
            db.execute('BEGIN IMMEDIATE')
            job = db.execute("""
                SELECT id FROM jobs WHERE state = 'queued' AND source = 'api'
                ORDER BY seq DESC LIMIT 1
            """).fetchone()
            if not job and forced_only:
                return None
            if job:
                job_id = job['id']
            else:
                case = db.execute("""
                    SELECT c.instance, c.exam, active.id FROM cases c
                    LEFT JOIN jobs active ON active.instance = c.instance AND active.exam = c.exam
                        AND active.source = 'background' AND active.state IN ('queued', 'running')
                    WHERE c.available = 1 AND coalesce(c.background_outcome, '') <> 'success'
                      AND active.state IS NOT 'running'
                    ORDER BY CASE WHEN c.background_outcome IS NULL THEN 0 ELSE (
                        SELECT count(*) FROM jobs finished
                        WHERE finished.instance = c.instance AND finished.exam = c.exam
                          AND finished.state = 'finished' AND finished.source = 'background'
                    ) END, c.has_reference DESC, active.id IS NULL, c.background_last_run, c.position
                    LIMIT 1
                """).fetchone()
                if not case:
                    return None
                job_id = (case['id'] or
                          self.insert(db, case['instance'], case['exam'], {'auto-strat': True}, 'background'))
            job = db.execute("""
                UPDATE jobs SET state = 'running', started_at = ?, attempts = attempts + 1
                WHERE id = ? RETURNING *
            """, (utcnow(), job_id)).fetchone()
            return {**job, 'options': json.loads(job['options'])}

    def has_forced_jobs(self):
        with self.connect() as db:
            return db.execute("""
                SELECT 1 FROM jobs WHERE source = 'api' AND state IN ('queued', 'running') LIMIT 1
            """).fetchone() is not None

    def requeue(self, job_id, *, staged=False):
        with self.connect() as db:
            db.execute("""
                UPDATE jobs SET state = 'queued', started_at = NULL, attempts = attempts - ?
                WHERE id = ? AND state = 'running'
            """, (not staged, job_id))

    def finish(self, job, result):
        if self.scorecard is not None:
            solver = result.get('solver', {})
            check_references(solver, self.scorecard.references)
            if solver.get('reference_disagreement'):
                result['outcome'] = 'internal-fail'
        with self.connect() as db:
            db.execute("""
                UPDATE jobs SET state = 'finished', finished_at = ?, result = ? WHERE id = ?
            """, (utcnow(), json.dumps(result), job['id']))
            case = job['instance'], job['exam']
            db.execute("UPDATE cases SET outcome = ? WHERE instance = ? AND exam = ?",
                       (result['outcome'], *case))
            if job['source'] == 'background':
                db.execute("""
                    UPDATE cases SET background_outcome = ?, background_last_run = ?
                    WHERE instance = ? AND exam = ?
                """, (result['outcome'], time_ns(), *case))
            else:
                db.execute("INSERT INTO notifications (job_id) VALUES (?)", (job['id'],))

    def get(self, job_id):
        with self.connect() as db:
            row = db.execute("SELECT * FROM jobs WHERE id = ?", (job_id,)).fetchone()
            if not row:
                return None
            job = dict(row)
            del job['seq']
            job['options'] = json.loads(job['options'])
            job['result'] = json.loads(job['result']) if job['result'] else None
            return job

    def list_jobs(self, *, state=None, outcome=None, instance=None, exam=None,
                  source=None, limit=50, offset=0):
        conditions, values = [], []
        if state is not None:
            conditions.append('state = ?')
            values.append(state)
        if outcome is not None:
            conditions.append("json_extract(result, '$.outcome') = ?")
            values.append(outcome)
        for column, value in (('instance', instance), ('exam', exam), ('source', source)):
            if value is not None:
                conditions.append(f'{column} = ?')
                values.append(value)
        where = f"WHERE {' AND '.join(conditions)}" if conditions else ''
        with self.connect() as db:
            total = db.execute(f'SELECT count(*) FROM jobs {where}', values).fetchone()[0]
            rows = db.execute(f"""
                SELECT id, instance, exam, options, source, state, attempts,
                       queued_at, started_at, finished_at, result
                FROM jobs {where} ORDER BY seq DESC LIMIT ? OFFSET ?
            """, [*values, limit, offset]).fetchall()
        jobs = []
        for row in rows:
            job = dict(row)
            job['options'] = json.loads(job['options'])
            job['result'] = json.loads(job['result']) if job['result'] else None
            jobs.append(job)
        return {'total': total, 'limit': limit, 'offset': offset, 'jobs': jobs}

    def finished_jobs(self, *, instance=None, exam=None, latest=False):
        """Stream lightweight comparison inputs, without the potentially large diagnostics."""
        conditions, values = ["state = 'finished'"], []
        for column, value in (('instance', instance), ('exam', exam)):
            if value is not None:
                conditions.append(f'{column} = ?')
                values.append(value)
        where = ' AND '.join(conditions)
        # JSON arrow extraction keeps JSON booleans and exact decimal strings
        # intact. The full solver/diagnostic JSON is only needed when comparing
        # two particular tests, not while scanning an entire campaign.
        projection = """
            j.id, j.instance, j.exam, j.options, j.source, j.attempts, j.finished_at,
            json_object(
                'outcome', j.result -> '$.outcome',
                'elapsed_seconds', j.result -> '$.elapsed_seconds',
                'cgroup_peak_bytes', j.result -> '$.cgroup_peak_bytes',
                'timeout_seconds', j.result -> '$.timeout_seconds',
                'memory_bytes', j.result -> '$.memory_bytes',
                'cpus', j.result -> '$.cpus', 'build', j.result -> '$.build',
                'solver', json_object(
                    'status', j.result -> '$.solver.status',
                    'solver_status', j.result -> '$.solver.solver_status',
                    'partial', j.result -> '$.solver.partial',
                    'variable_limit', j.result -> '$.solver.variable_limit',
                    'reference_disagreement', j.result -> '$.solver.reference_disagreement',
                    'model_sha256', j.result -> '$.solver.model_sha256',
                    'properties_sha256', j.result -> '$.solver.properties_sha256',
                    'config', json_object('exam', j.result -> '$.solver.config.exam'),
                    'result', json_object(
                        'states', j.result -> '$.solver.result.states',
                        'transitions', j.result -> '$.solver.result.transitions',
                        'max_token_per_marking', j.result -> '$.solver.result.max_token_per_marking',
                        'max_token_in_place', j.result -> '$.solver.result.max_token_in_place',
                        'deadlocks', j.result -> '$.solver.result.deadlocks',
                        'verdicts', json(coalesce(json_extract(j.result, '$.solver.result.verdicts'), '{}'))
                    )
                )
            ) AS result
        """
        selection = f'SELECT {projection} FROM jobs j WHERE {where}'
        if latest:
            selection = f"""
                SELECT {projection} FROM jobs j JOIN (
                    SELECT id, row_number() OVER (
                        PARTITION BY instance, exam ORDER BY finished_at DESC, seq DESC
                    ) AS rank FROM jobs WHERE {where}
                ) ranked USING(id) WHERE ranked.rank = 1
            """
        with self.connect() as db:
            for row in db.execute(f'{selection} ORDER BY j.finished_at, j.seq', values):
                job = dict(row)
                job['options'] = json.loads(job['options'])
                job['result'] = json.loads(job['result'])
                yield job

    def score(self, db):
        if self.scorecard is None:
            return None
        with self.score_lock:
            version = tuple(db.execute("""
                SELECT count(*), max(finished_at) FROM jobs WHERE state = 'finished'
            """).fetchone())
            if self.score_cache is not None and self.score_cache[0] == version:
                return self.score_cache[1]
            verified = Counter(correct=0, missed=0, points=0, possible=0)
            unverified = Counter(computed=0, missed=0, potential_points=0, possible=0)
            categories = {name: Counter(tested=0, total=0, points=0, possible=0,
                                        verified_points=0, verified_possible=0,
                                        potential_points=0, unverified_possible=0)
                          for name in CATEGORIES}
            for case in self.scorecard.catalogue.values():
                category = mcc_category(case['exam'])
                if category: categories[category]['total'] += 1
            for row in db.execute("""
                WITH latest AS (
                    SELECT (SELECT id FROM jobs
                        WHERE instance = c.instance AND exam = c.exam AND state = 'finished'
                        ORDER BY finished_at DESC, seq DESC LIMIT 1) AS id
                    FROM cases c WHERE c.available = 1
                )
                SELECT j.instance, j.exam, json_extract(j.result, '$.solver') AS solver
                FROM latest JOIN jobs j ON latest.id = j.id
                WHERE j.result IS NOT NULL
            """):
                verified_case, unverified_case = self.scorecard.score(
                    row['instance'], row['exam'], json.loads(row['solver'] or '{}'))
                verified.update(verified_case)
                unverified.update(unverified_case)
                category = mcc_category(row['exam'])
                if category:
                    item = categories[category]
                    item['tested'] += 1
                    item['verified_points'] += verified_case['points']
                    item['verified_possible'] += verified_case['possible']
                    item['potential_points'] += unverified_case['potential_points']
                    item['unverified_possible'] += unverified_case['possible']
                    item['points'] += verified_case['points'] + unverified_case['potential_points']
                    item['possible'] += verified_case['possible'] + unverified_case['possible']
            score = {
                group: {key: float(value) if isinstance(value, Fraction) else value
                        for key, value in totals.items()}
                for group, totals in (('verified', verified), ('unverified', unverified))
            }
            score['categories'] = {
                name: {key: float(value) if isinstance(value, Fraction) else value
                       for key, value in values.items()}
                for name, values in categories.items()
            }
            self.score_cache = version, score
            return score

    def summary(self):
        counts = dict.fromkeys(OUTCOMES, 0)
        with self.connect() as db:
            db.execute('BEGIN')
            counts.update(db.execute("""
                SELECT coalesce(outcome, 'not-tested'), count(*) FROM cases
                WHERE available = 1 GROUP BY outcome
            """).fetchall())
            running = [dict(row) for row in db.execute("""
                SELECT id, instance, exam, source, started_at, attempts FROM jobs
                WHERE state = 'running' ORDER BY started_at DESC, seq DESC
            """)]
            queued = [dict(row) for row in db.execute("""
                SELECT id, instance, exam, source FROM jobs
                WHERE state = 'queued' AND source = 'api' ORDER BY seq DESC
            """)]
            score = self.score(db)
        return {'edition': 2026, 'total': sum(counts.values()), 'counts': counts,
                'running': running, 'queued': queued, 'score': score}

    def list_cases(self, *, outcome=None, limit=100, offset=0):
        conditions, values = ['available = 1'], []
        if outcome is not None:
            if outcome == 'not-tested':
                conditions.append('outcome IS NULL')
            else:
                conditions.append('outcome = ?')
                values.append(outcome)
        where = 'WHERE ' + ' AND '.join(conditions)
        with self.connect() as db:
            total = db.execute(f'SELECT count(*) FROM cases {where}', values).fetchone()[0]
            rows = db.execute(f"""
                SELECT c.instance, c.exam, coalesce(c.outcome, 'not-tested') AS outcome,
                       (SELECT j.id FROM jobs j WHERE j.instance = c.instance AND j.exam = c.exam
                        ORDER BY j.seq DESC LIMIT 1) AS latest_job_id,
                       (SELECT j.state FROM jobs j WHERE j.instance = c.instance AND j.exam = c.exam
                        ORDER BY j.seq DESC LIMIT 1) AS latest_job_state,
                       (SELECT j.source FROM jobs j WHERE j.instance = c.instance AND j.exam = c.exam
                        ORDER BY j.seq DESC LIMIT 1) AS latest_job_source
                FROM cases c {where}
                ORDER BY (SELECT j.seq FROM jobs j WHERE j.instance = c.instance AND j.exam = c.exam
                          ORDER BY j.seq DESC LIMIT 1) DESC, c.position
                LIMIT ? OFFSET ?
            """, [*values, limit, offset]).fetchall()
        return {'total': total, 'limit': limit, 'offset': offset,
                'cases': [dict(row) for row in rows]}

    def pending_notifications(self):
        with self.connect() as db:
            return db.execute("""
                SELECT id, instance, exam, result FROM notifications
                JOIN jobs ON jobs.id = notifications.job_id ORDER BY seq
            """).fetchall()

    def notification_sent(self, job_id):
        with self.connect() as db:
            db.execute("DELETE FROM notifications WHERE job_id = ?", (job_id,))
