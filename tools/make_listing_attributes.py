"""Builds raw/listing_attributes.csv: public listing attributes of the properties in the choice-set file,
from the scraping dataset (public Booking.com data, no participant data).
usage: python tools/make_listing_attributes.py <choice_sets_with_substitutes.json> <scraping_dataset.parquet> <out.csv>
One row per property x scraped check-in weekend: price_total and free cancellation vary by weekend,
stars / review score / review count / location score / distance to centre are properties' own."""
import json, sys
import pandas as pd

cs_path, scrape_path, out_path = sys.argv[1:4]
cs = json.load(open(cs_path, encoding="utf-8"))
ids = {}
for city in cs.values():
    for grp in ("choice_sets", "substitute_pools"):
        for L in city[grp].values():
            for p in (L if isinstance(L, list) else [L]):
                ids[p["property_id"]] = (p["city_slug"], p["property_slug"])
s = pd.read_parquet(scrape_path)
s = s[s["property_id"].isin(ids)].copy()
s["city"] = s["property_id"].map(lambda i: ids[i][0])
s["property_slug"] = s["property_id"].map(lambda i: ids[i][1])
s["checkin"] = pd.to_datetime(s["checkin"]).dt.strftime("%Y-%m-%d")
s["free_cancellation"] = s["free_cancellation_until"].notna().astype(int)
fixed = ["stars", "review_score", "review_count", "location_score", "distance_to_centre_km"]
prop = s.sort_values("scrape_datetime").groupby("property_id")[fixed].agg(
    lambda x: x.dropna().iloc[-1] if x.notna().any() else float("nan"))
wk = (s.sort_values("scrape_datetime").drop_duplicates(["property_id", "checkin"], keep="last")
        [["property_id", "city", "property_slug", "checkin", "price_total", "free_cancellation"]])
out = wk.merge(prop, left_on="property_id", right_index=True).drop(columns="property_id")
out.sort_values(["city", "property_slug", "checkin"]).to_csv(out_path, index=False)
print(len(out), "rows,", out["property_slug"].nunique(), "properties of", len(ids))
