"""10_scrape_tm_leagues.py
Scrapes Transfermarkt league transfer pages (all arrivals and departures, loans included,
internal moves excluded) for 2012/13-2026/27. Writes one CSV row per move.
Polite: one request every ~3 s, raw HTML is not kept. Rerun skips pages already parsed.
"""
import csv, os, re, sys, time, subprocess
from bs4 import BeautifulSoup

ROOT = os.path.expanduser("~/Documents/ECON1432_brexit_football")
OUT = os.path.join(ROOT, "data/raw/tm_scrape/tm_league_moves.csv")
LEAGUES = {  # code: slug
    "SA1": "saudi-pro-league", "UAE1": "uae-pro-league", "IND1": "indian-super-league",
    "QSL": "qatar-stars-league",
    "GB1": "premier-league", "GB2": "championship", "SC1": "scottish-premiership",
    "ES1": "laliga", "IT1": "serie-a", "L1": "bundesliga", "FR1": "ligue-1",
    "NL1": "eredivisie", "PO1": "liga-nos", "BE1": "jupiler-pro-league",
    # third/fourth tiers (added for the money gradient): England's League One and Two vs
    # Germany's 3. Liga and France's National
    "GB3": "league-one", "GB4": "league-two", "L3": "3-liga", "FR3": "championnat-national",
}
SEASONS = range(2012, 2027)
UA = "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124 Safari/537.36"
FIELDS = ["league", "season", "club_id", "club_name", "dir", "player_id", "player", "age",
          "nat1", "nat2", "pos", "mv", "other_club_id", "other_club", "other_country", "fee"]

done = set()
if os.path.exists(OUT):
    with open(OUT) as f:
        for r in csv.DictReader(f):
            done.add((r["league"], r["season"]))

def fetch(url):
    for attempt in range(4):
        p = subprocess.run(["curl", "-s", "-m", "60", "-A", UA, "-H", "Accept-Language: en-US", url],
                           capture_output=True)
        if p.returncode == 0 and len(p.stdout) > 50000:
            return p.stdout.decode("utf-8", "replace")
        time.sleep(10 * (attempt + 1))
    return None

def parse(html, league, season):
    soup = BeautifulSoup(html, "lxml")
    rows = []
    for h2 in soup.select("h2.content-box-headline--logo"):
        a = h2.find("a", href=re.compile(r"/verein/\d+"))
        if not a:
            continue
        cid = re.search(r"/verein/(\d+)", a["href"]).group(1)
        cname = a.get("title", "").replace("Array", "")
        box = h2.find_parent("div", class_="box")
        for tbl in box.select("div.responsive-table table"):
            th = tbl.find("th")
            d = "in" if th and th.get_text(strip=True) == "In" else "out"
            for tr in tbl.select("tbody tr"):
                tds = tr.find_all("td", recursive=False)
                if len(tds) < 9:
                    continue
                pa = tds[0].find("a", href=re.compile(r"/spieler/\d+"))
                if not pa:
                    continue
                nats = [i.get("title", "") for i in tds[2].find_all("img")]
                oc = tds[6].find("a", href=re.compile(r"/verein/\d+"))
                ocf = tds[7].find("img")
                rows.append(dict(
                    league=league, season=season, club_id=cid, club_name=cname, dir=d,
                    player_id=re.search(r"/spieler/(\d+)", pa["href"]).group(1),
                    player=pa.get("title", ""), age=tds[1].get_text(strip=True),
                    nat1=nats[0] if nats else "", nat2=nats[1] if len(nats) > 1 else "",
                    pos=tds[4].get_text(strip=True), mv=tds[5].get_text(strip=True),
                    other_club_id=re.search(r"/verein/(\d+)", oc["href"]).group(1) if oc else "",
                    other_club=oc.get("title", "") if oc else tds[7].get_text(" ", strip=True),
                    other_country=ocf.get("title", "") if ocf else "",
                    fee=tds[8].get_text(" ", strip=True)))
    return rows

new = not os.path.exists(OUT)
with open(OUT, "a", newline="") as f:
    w = csv.DictWriter(f, fieldnames=FIELDS)
    if new:
        w.writeheader()
    for lg, slug in LEAGUES.items():
        for s in SEASONS:
            if (lg, str(s)) in done or (lg in ("GB3", "GB4", "L3", "FR3") and s < 2014):
                continue
            url = f"https://www.transfermarkt.com/{slug}/transfers/wettbewerb/{lg}/plus/?saison_id={s}&s_w=&leihe=1&intern=0"
            html = fetch(url)
            if html is None:
                print(f"FAIL {lg} {s}", flush=True); continue
            rows = parse(html, lg, s)
            w.writerows(rows); f.flush()
            print(f"{lg} {s}: {len(rows)} rows", flush=True)
            time.sleep(3)
