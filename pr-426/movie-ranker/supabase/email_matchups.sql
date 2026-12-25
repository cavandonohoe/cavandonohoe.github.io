-- Daily emailed matchups for the personal ranking.
--
-- scripts/movie_ranker_daily_matchup.py inserts one row a day (service role)
-- and emails two vote links. Each link opens movie_ranker_vote.html on the
-- site, which calls record_email_vote() with the public anon key. The vote is
-- appended to ranker_state.comparisons, the same list that
-- scripts/update_movie_ranker_personal.R replays for my_imdb.html.
--
-- Run once in the Supabase SQL Editor. Safe to re-run.

create table if not exists public.email_matchups (
  token          uuid        primary key default gen_random_uuid(),
  a_tconst       text        not null,
  b_tconst       text        not null,
  a_title        text        not null,
  b_title        text        not null,
  a_elo          integer     not null,
  b_elo          integer     not null,
  your_rating    integer     not null,
  created_at     timestamptz not null default now(),
  voted_at       timestamptz,
  winner_tconst  text
);

-- RLS on with no policies: anon and authenticated users can't read or write
-- the table directly. Only the service role and the two security definer
-- functions below touch it, and both require knowing a row's token.
alter table public.email_matchups enable row level security;

create or replace function public.get_email_matchup(p_token uuid)
returns json
language sql
stable
security definer
set search_path = public
as $$
  select json_build_object(
    'a_tconst', a_tconst,
    'b_tconst', b_tconst,
    'a_title', a_title,
    'b_title', b_title,
    'your_rating', your_rating,
    'voted_at', voted_at,
    'winner_tconst', winner_tconst
  )
  from public.email_matchups
  where token = p_token;
$$;

create or replace function public.record_email_vote(p_token uuid, p_winner text)
returns json
language plpgsql
security definer
set search_path = public
as $$
declare
  m        public.email_matchups%rowtype;
  loser    text;
  w_before integer;
  l_before integer;
  delta    integer;
begin
  select * into m from public.email_matchups where token = p_token for update;
  if not found then
    raise exception 'unknown matchup' using errcode = 'P0002';
  end if;

  if m.voted_at is not null then
    return json_build_object(
      'status', 'already_voted',
      'winner_tconst', m.winner_tconst,
      'a_tconst', m.a_tconst, 'a_title', m.a_title,
      'b_tconst', m.b_tconst, 'b_title', m.b_title
    );
  end if;

  if p_winner = m.a_tconst then
    loser := m.b_tconst; w_before := m.a_elo; l_before := m.b_elo;
  elsif p_winner = m.b_tconst then
    loser := m.a_tconst; w_before := m.b_elo; l_before := m.a_elo;
  else
    raise exception 'winner is not in this matchup' using errcode = '22023';
  end if;

  -- K = 32, same as elo.ts and update_movie_ranker_personal.R. The replay in
  -- the R script recomputes ratings from scratch; these fields are a record.
  delta := round(32 * (1 - 1 / (1 + power(10, (l_before - w_before) / 400.0))));

  update public.ranker_state
  set comparisons = coalesce(comparisons, '[]'::jsonb) || jsonb_build_array(
        jsonb_build_object(
          'id', gen_random_uuid(),
          'created_at',
            to_char(now() at time zone 'utc', 'YYYY-MM-DD"T"HH24:MI:SS.MS"Z"'),
          'winner_title_id', p_winner,
          'loser_title_id', loser,
          'winner_rating_before', w_before,
          'winner_rating_after', w_before + delta,
          'loser_rating_before', l_before,
          'loser_rating_after', l_before - delta,
          'source', 'email'
        )
      ),
      version = version + 1,
      updated_at = now()
  where id = 'singleton';

  if not found then
    raise exception 'ranker_state singleton row is missing';
  end if;

  update public.email_matchups
  set voted_at = now(), winner_tconst = p_winner
  where token = p_token;

  return json_build_object(
    'status', 'recorded',
    'winner_tconst', p_winner,
    'a_tconst', m.a_tconst, 'a_title', m.a_title,
    'b_tconst', m.b_tconst, 'b_title', m.b_title
  );
end;
$$;

revoke all on function public.get_email_matchup(uuid) from public;
revoke all on function public.record_email_vote(uuid, text) from public;
grant execute on function public.get_email_matchup(uuid) to anon, authenticated;
grant execute on function public.record_email_vote(uuid, text) to anon, authenticated;
