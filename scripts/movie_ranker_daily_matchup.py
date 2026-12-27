#!/usr/bin/env python3
"""Pick one tie-breaking movie-ranker matchup and email two vote links.

The matchup is drawn from titles that share a star rating (and a kind group:
movies + TV movies, or series + mini-series), favoring the titles with the
fewest comparisons so the biggest ties get broken first. The row goes into
public.email_matchups; each vote link opens movie_ranker_vote.html, which
records the result in ranker_state.comparisons.

Environment:
  MOVIE_RANKER_SUPABASE_URL, MOVIE_RANKER_SUPABASE_SERVICE_KEY  (always)
  SMTP_USERNAME, SMTP_APP_PASSWORD  (only with --send; the email goes from
                                     and to SMTP_USERNAME)
  VOTE_PAGE_URL  (optional, defaults to the live site)

Without --send it only prints the pick: nothing is written or emailed.
No third-party packages are required.
"""

import argparse
import html
import json
import os
import random
import smtplib
import ssl
import urllib.error
import urllib.parse
import urllib.request
from collections import defaultdict
from email.message import EmailMessage

K_FACTOR = 32
DEFAULT_VOTE_PAGE = "https://cavandonohoe.github.io/movie_ranker_vote.html"
KIND_GROUP = {"movie": "movie", "tv_movie": "movie", "series": "series", "mini_series": "series"}
GROUP_LABEL = {"movie": "movies", "series": "series"}


def anchor(your_rating: int) -> int:
    return 800 + your_rating * 50


class Supabase:
    def __init__(self, url: str, key: str) -> None:
        self.base = url.rstrip("/") + "/rest/v1"
        self.headers = {
            "apikey": key,
            "Authorization": f"Bearer {key}",
            "Accept": "application/json",
            "User-Agent": "cavandonohoe.github.io/movie-ranker-daily-matchup",
        }

    def request(self, method: str, path: str, body=None, extra_headers=None):
        headers = dict(self.headers, **(extra_headers or {}))
        data = None
        if body is not None:
            data = json.dumps(body).encode()
            headers["Content-Type"] = "application/json"
        req = urllib.request.Request(self.base + path, data=data, headers=headers, method=method)
        with urllib.request.urlopen(req, timeout=30) as resp:
            raw = resp.read()
        return json.loads(raw) if raw else None


def current_stats(titles, state):
    """Replay comparisons like update_movie_ranker_personal.R does."""
    stats = {
        t["tconst"]: {"elo": anchor(t["your_rating"]), "n": 0}
        for t in titles
    }
    comparisons = sorted(state.get("comparisons") or [], key=lambda c: c.get("created_at") or "")
    seen_pairs = set()
    for c in comparisons:
        w, l = stats.get(c.get("winner_title_id")), stats.get(c.get("loser_title_id"))
        if w is None or l is None:
            continue
        expected_w = 1 / (1 + 10 ** ((l["elo"] - w["elo"]) / 400))
        expected_l = 1 / (1 + 10 ** ((w["elo"] - l["elo"]) / 400))
        w["elo"] = round(w["elo"] + K_FACTOR * (1 - expected_w))
        l["elo"] = round(l["elo"] + K_FACTOR * (0 - expected_l))
        w["n"] += 1
        l["n"] += 1
        seen_pairs.add(frozenset((c["winner_title_id"], c["loser_title_id"])))
    for o in state.get("overrides") or []:
        if o.get("title_id") in stats:
            stats[o["title_id"]]["elo"] = round(float(o["rating"]))
    graduated = {t for ids in (state.get("graduates") or {}).values() for t in ids or []}
    return stats, seen_pairs, graduated


def pick_matchup(titles, stats, seen_pairs, graduated, pending_pairs, rng):
    buckets = defaultdict(list)
    for t in titles:
        group = KIND_GROUP.get(t["kind"])
        if group and t["tconst"] not in graduated:
            buckets[(group, t["your_rating"])].append(t)
    candidates = [t for b in buckets.values() if len(b) >= 2 for t in b]
    if not candidates:
        raise SystemExit("No star bucket has two rankable titles.")

    # First pick: one of the least-compared titles anywhere.
    fewest = min(stats[t["tconst"]]["n"] for t in candidates)
    first = rng.choice([t for t in candidates if stats[t["tconst"]]["n"] == fewest])
    group = KIND_GROUP[first["kind"]]
    first_elo = stats[first["tconst"]]["elo"]

    # Partner: same bucket, not already compared or pending, fewest
    # comparisons first, then closest Elo. Random among the best few.
    def ok(t):
        pair = frozenset((first["tconst"], t["tconst"]))
        return t["tconst"] != first["tconst"] and pair not in seen_pairs and pair not in pending_pairs

    partners = [t for t in buckets[(group, first["your_rating"])] if ok(t)]
    if not partners:
        partners = [t for t in buckets[(group, first["your_rating"])] if t["tconst"] != first["tconst"]]
    partners.sort(key=lambda t: (stats[t["tconst"]]["n"], abs(stats[t["tconst"]]["elo"] - first_elo)))
    second = rng.choice(partners[:5])
    pair = [first, second]
    rng.shuffle(pair)
    return pair, group


def label(t) -> str:
    return f"{t['title']} ({t['year']})" if t.get("year") else t["title"]


def build_email(a, b, group, token, vote_page):
    def link(t):
        return vote_page + "?" + urllib.parse.urlencode({"t": token, "w": t["tconst"]})

    stars = a["your_rating"]
    subject = f"Today's matchup: {label(a)} vs {label(b)}"
    text = (
        f"Both are {stars}/10 {GROUP_LABEL[group]} for you. Which one is better?\n\n"
        f"{label(a)}: {link(a)}\n\n"
        f"{label(b)}: {link(b)}\n\n"
        "One click records the vote. Rankings on my_imdb.html refresh within 6 hours.\n"
    )

    def card(t):
        poster = ""
        if t.get("image_url"):
            poster = (
                f'<img src="{html.escape(t["image_url"])}" alt="" width="140" '
                'style="display:block;margin:0 auto 10px;border-radius:6px">'
            )
        return (
            '<td style="width:50%;padding:8px;text-align:center;vertical-align:top">'
            f"{poster}"
            f'<a href="{html.escape(link(t))}" style="display:inline-block;padding:12px 16px;'
            "background:#1f6feb;color:#fff;text-decoration:none;border-radius:6px;"
            f'font-weight:600">{html.escape(label(t))}</a></td>'
        )

    body_html = (
        '<div style="font-family:-apple-system,Segoe UI,Helvetica,Arial,sans-serif;'
        'max-width:520px;margin:0 auto">'
        f"<p>Both are <b>{stars}/10 {GROUP_LABEL[group]}</b> for you. Which one is better?</p>"
        f'<table role="presentation" style="width:100%"><tr>{card(a)}{card(b)}</tr></table>'
        '<p style="color:#666;font-size:13px">One click records the vote. Rankings on '
        "my_imdb.html refresh within 6 hours.</p></div>"
    )
    return subject, text, body_html


def send_email(subject, text, body_html):
    username = os.environ.get("SMTP_USERNAME", "").strip()
    password = os.environ.get("SMTP_APP_PASSWORD", "").strip()
    if not username or not password:
        raise SystemExit("Missing SMTP_USERNAME or SMTP_APP_PASSWORD.")
    message = EmailMessage()
    message["From"] = username
    message["To"] = username
    message["Subject"] = subject
    message.set_content(text)
    message.add_alternative(body_html, subtype="html")
    with smtplib.SMTP("smtp.gmail.com", 587, timeout=30) as smtp:
        smtp.ehlo()
        smtp.starttls(context=ssl.create_default_context())
        smtp.ehlo()
        smtp.login(username, password)
        smtp.send_message(message)
    print("Gmail SMTP accepted the matchup email (recipient redacted from logs).")


def verify_vote_page(vote_page: str) -> None:
    """Fail before saving or emailing a matchup if the voting page isn't live."""
    # No token or winner in the request, so this check cannot record a vote.
    request = urllib.request.Request(
        vote_page,
        headers={"User-Agent": "cavandonohoe.github.io/movie-ranker-daily-matchup"},
    )
    try:
        with urllib.request.urlopen(request, timeout=15) as response:
            page = response.read()
    except (urllib.error.URLError, TimeoutError) as err:
        raise SystemExit(
            f"Voting page is unavailable ({err}). Wait for the site deployment "
            "to finish and rerun this workflow; no matchup was saved or emailed."
        ) from err
    if b'id="vote-box"' not in page or b"record_email_vote" not in page:
        raise SystemExit(
            "Voting page is not ready. Wait for the site deployment to finish "
            "and rerun this workflow; no matchup was saved or emailed."
        )


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--send", action="store_true", help="Save the matchup and send the email")
    parser.add_argument("--seed", type=int, default=None, help="Random seed (testing)")
    args = parser.parse_args()

    url = os.environ.get("MOVIE_RANKER_SUPABASE_URL", "").strip()
    key = os.environ.get("MOVIE_RANKER_SUPABASE_SERVICE_KEY", "").strip()
    if not url or not key:
        raise SystemExit("Missing MOVIE_RANKER_SUPABASE_URL or MOVIE_RANKER_SUPABASE_SERVICE_KEY.")
    vote_page = os.environ.get("VOTE_PAGE_URL", "").strip() or DEFAULT_VOTE_PAGE
    if args.send:
        verify_vote_page(vote_page)
    db = Supabase(url, key)
    rng = random.Random(args.seed)

    titles = db.request(
        "GET",
        "/titles?select=tconst,title,year,kind,your_rating,image_url&your_rating=not.is.null",
        extra_headers={"Range": "0-9999"},
    )
    state_rows = db.request("GET", "/ranker_state?id=eq.singleton&select=comparisons,overrides,graduates")
    if not state_rows:
        raise SystemExit("ranker_state singleton row is missing.")
    try:
        pending = db.request("GET", "/email_matchups?select=a_tconst,b_tconst&voted_at=is.null")
    except urllib.error.HTTPError as err:
        if err.code != 404 or args.send:
            raise SystemExit(
                f"Can't read email_matchups (HTTP {err.code}). "
                "Run movie-ranker/supabase/email_matchups.sql in the Supabase SQL Editor first."
            )
        print("email_matchups table not found yet; continuing the dry run without it.")
        pending = []
    pending_pairs = {frozenset((p["a_tconst"], p["b_tconst"])) for p in pending}

    stats, seen_pairs, graduated = current_stats(titles, state_rows[0])
    (a, b), group = pick_matchup(titles, stats, seen_pairs, graduated, pending_pairs, rng)
    print(
        f"Pick ({a['your_rating']}/10 {GROUP_LABEL[group]}): "
        f"{label(a)} [n={stats[a['tconst']]['n']}, elo={stats[a['tconst']]['elo']}] vs "
        f"{label(b)} [n={stats[b['tconst']]['n']}, elo={stats[b['tconst']]['elo']}]"
    )
    print(f"Unvoted emailed matchups so far: {len(pending)}")

    if not args.send:
        print("DRY RUN: nothing saved, no email sent.")
        return

    row = db.request(
        "POST",
        "/email_matchups",
        body={
            "a_tconst": a["tconst"],
            "b_tconst": b["tconst"],
            "a_title": label(a),
            "b_title": label(b),
            "a_elo": stats[a["tconst"]]["elo"],
            "b_elo": stats[b["tconst"]]["elo"],
            "your_rating": a["your_rating"],
        },
        extra_headers={"Prefer": "return=representation"},
    )
    send_email(*build_email(a, b, group, row[0]["token"], vote_page))


if __name__ == "__main__":
    main()
