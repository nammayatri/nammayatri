"""Mock Google Maps APIs — replaces the Haskell mock-google-exe (port 8019).

Routes (mounted under any path containing "/maps"):
  GET  /maps/distancematrix/json
  GET  /maps/directions/json
  GET  /maps/place/autocomplete/json
  GET  /maps/place/details/json
  POST /maps/places/:autocomplete      (Places API New)
  GET  /maps/places/{placeId}          (Places API New)
  POST /maps/directions/v2:computeRoutes
  GET  /maps/geocode/json
  GET  /maps/roads/snapToRoads

Returns minimal Google-shaped responses. The Haskell mock had a hand-curated
Place table to make distances deterministic per origin/destination; the Python
port derives directions distance/duration from the straight-line distance between
origin and destination (x1.3 road factor, ~30 km/h), so fares follow the destination.
Place search returns real places near the rider from Photon (OpenStreetMap), falling
back to a few fixed Bangalore places when Photon can't be reached.
"""

import base64
import math
import re
import os
import urllib.request
import json as _json
from urllib.parse import parse_qs, urlencode, urlparse


def _osrm_base_url():
    return os.environ.get("OSRM_HOST", "http://localhost:5001")


def _osrm_table(coords):
    # coords = list of "lat,lon" strings
    # OSRM expects lon,lat order
    coord_str = ";".join(
        f"{lon},{lat}" for lat, lon in (c.split(",") for c in coords)
    )
    url = f"{_osrm_base_url()}/table/v1/driving/{coord_str}?annotations=duration,distance"
    try:
        with urllib.request.urlopen(url, timeout=2) as resp:
            data = _json.loads(resp.read())
        return data.get("distances"), data.get("durations")
    except Exception:
        return None, None


def _qp(handler):
    return parse_qs(urlparse(handler.path).query)


def _distance_matrix(handler):
    qp = _qp(handler)
    origins = (qp.get("origins", [""])[0] or "").split("|")
    destinations = (qp.get("destinations", [""])[0] or "").split("|")

    # Try OSRM /table for real road distances.
    # Feed origins first then destinations; slice the origin rows and
    # destination columns out of the resulting N×N matrix.
    # Falls back to hardcoded 5000m if OSRM is unreachable.
    all_coords = origins + destinations
    distances, durations = _osrm_table(all_coords)

    def el(dist_val, dur_val):
        d = round(dist_val) if dist_val is not None else 5000
        t = round(dur_val) if dur_val is not None else 600
        return {
            "distance": {"text": f"{d} m", "value": d},
            "duration": {"text": f"{t // 60} mins", "value": t},
            "status": "OK",
        }

    def fallback_el():
        return {
            "distance": {"text": "5 km", "value": 5000},
            "duration": {"text": "10 mins", "value": 600},
            "status": "OK",
        }

    n_orig = len(origins)
    rows = []
    for i in range(n_orig):
        elements = []
        for j in range(len(destinations)):
            dest_col = n_orig + j
            try:
                dist_val = distances[i][dest_col] if distances else None
                dur_val = durations[i][dest_col] if durations else None
                elements.append(el(dist_val, dur_val))
            except (TypeError, IndexError):
                elements.append(fallback_el())
        rows.append({"elements": elements})

    return {
        "destination_addresses": destinations,
        "origin_addresses": origins,
        "rows": rows,
        "status": "OK",
    }


_ROAD_FACTOR = 1.3  # straight line -> rough road distance
_SPEED_MPS = 30 * 1000 / 3600


def _road_estimate(origin, destination):
    """(meters, seconds) from the straight-line distance between two "lat,lon" strings,
    so fares follow the destination; (5000, 600) when either point doesn't parse."""
    try:
        (lat1, lon1), (lat2, lon2) = ((float(x) for x in s.split(",")) for s in (origin, destination))
    except (ValueError, AttributeError):
        return 5000, 600
    meters = round(_straight_meters(lat1, lon1, lat2, lon2) * _ROAD_FACTOR)
    return meters, round(meters / _SPEED_MPS)


def _encode_polyline(points):
    """Google's encoded-polyline format for a list of (lat, lon)."""
    out, prev_lat, prev_lon = [], 0, 0
    for lat, lon in points:
        ilat, ilon = round(lat * 1e5), round(lon * 1e5)
        for delta in (ilat - prev_lat, ilon - prev_lon):
            v = ~(delta << 1) if delta < 0 else delta << 1
            while v >= 0x20:
                out.append(chr((0x20 | (v & 0x1F)) + 63))
                v >>= 5
            out.append(chr(v + 63))
        prev_lat, prev_lon = ilat, ilon
    return "".join(out)


# Points on the mock's straight route line. The driver app redraws the pickup
# route whenever the driver is more than 20 m off it, so the line needs points
# along the way, not just the two ends.
_ROUTE_POINTS = 20


def _straight_polyline(lat1, lon1, lat2, lon2):
    """A straight route from origin to destination, as an encoded polyline."""
    return _encode_polyline(
        [
            (lat1 + (lat2 - lat1) * i / _ROUTE_POINTS, lon1 + (lon2 - lon1) * i / _ROUTE_POINTS)
            for i in range(_ROUTE_POINTS + 1)
        ]
    )


def _directions(handler):
    qp = _qp(handler)
    origin = qp.get("origin", [""])[0]
    destination = qp.get("destination", [""])[0]

    def _ll(s):
        try:
            lat, lon = s.split(",")
            return {"lat": float(lat), "lng": float(lon)}
        except (ValueError, AttributeError):
            return {"lat": 12.97, "lng": 77.59}

    start_loc = _ll(origin)
    end_loc = _ll(destination)
    meters, seconds = _road_estimate(origin, destination)
    distance = {"text": f"{meters / 1000:.1f} km", "value": meters}
    duration = {"text": f"{seconds // 60} mins", "value": seconds}
    line = _straight_polyline(start_loc["lat"], start_loc["lng"], end_loc["lat"], end_loc["lng"])
    leg = {
        "distance": distance,
        "duration": duration,
        "end_address": destination,
        "end_location": end_loc,
        "start_address": origin,
        "start_location": start_loc,
        "steps": [
            {
                "distance": distance,
                "duration": duration,
                "end_location": end_loc,
                "html_instructions": "Head to destination",
                "polyline": {"points": line},
                "start_location": start_loc,
                "travel_mode": "DRIVING",
            }
        ],
    }
    route = {
        "bounds": {"northeast": end_loc, "southwest": start_loc},
        "copyrights": "Mock data",
        "legs": [leg],
        "overview_polyline": {"points": line},
        "summary": "Mock route",
        "warnings": [],
        "waypoint_order": [],
    }
    return {"geocoded_waypoints": [], "routes": [route], "status": "OK"}


# Place search is answered by Photon (https://photon.komoot.io), a free search
# over OpenStreetMap data: real places near the rider, in any city. PHOTON_URL
# points it at another Photon server (e.g. a self-hosted one).
_PHOTON_URL = os.environ.get("PHOTON_URL", "https://photon.komoot.io")
_PHOTON_TIMEOUT_S = 3
_PHOTON_LIMIT = 5
_USER_AGENT = "nammayatri-devbox-mock/1.0"

# A Photon result's id carries its point and label ("osm_<lat>_<lon>_<base64url label>"),
# so place details answer from the id alone, with no second call and no stored state.
_PLACE_ID_PREFIX = "osm_"
_MAX_LABEL_CHARS = 100


def _straight_meters(lat1, lon1, lat2, lon2):
    """Great-circle distance in meters."""
    p1, p2 = math.radians(lat1), math.radians(lat2)
    a = math.sin((p2 - p1) / 2) ** 2 + math.cos(p1) * math.cos(p2) * math.sin(math.radians(lon2 - lon1) / 2) ** 2
    return 2 * 6371000 * math.asin(math.sqrt(a))


def _photon_label(props):
    """"Name, street, area, city, state" from a Photon feature, without repeats or blanks."""
    street = " ".join(p for p in (props.get("housenumber"), props.get("street")) if p)
    parts = []
    for part in (props.get("name"), street, props.get("district"), props.get("city"), props.get("state")):
        if part and part not in parts:
            parts.append(part)
    return ", ".join(parts)[:_MAX_LABEL_CHARS]


def _photon_search(text, centre):
    """[(label, lat, lon)] from Photon for the typed text, nearest to centre first;
    [] when the text is blank or Photon fails, is slow or finds nothing."""
    if not text.strip():
        return []
    params = {"q": text, "limit": _PHOTON_LIMIT, "lang": "en"}
    if centre:
        params["lat"], params["lon"] = centre
    req = urllib.request.Request(f"{_PHOTON_URL}/api/?{urlencode(params)}", headers={"User-Agent": _USER_AGENT})
    try:
        with urllib.request.urlopen(req, timeout=_PHOTON_TIMEOUT_S) as resp:
            features = _json.loads(resp.read()).get("features", [])
        places = []
        for f in features:
            lon, lat = f["geometry"]["coordinates"][:2]
            label = _photon_label(f.get("properties", {}))
            if label and all(label != seen for seen, _, _ in places):
                places.append((label, float(lat), float(lon)))
        return places
    except Exception:
        return []


def _photon_place_id(label, lat, lon):
    encoded = base64.urlsafe_b64encode(label.encode()).decode().rstrip("=")
    return f"{_PLACE_ID_PREFIX}{lat:.6f}_{lon:.6f}_{encoded}"


def _place_from_photon_id(place_id):
    """(label, lat, lon) from an id made by _photon_place_id, or None."""
    if not place_id.startswith(_PLACE_ID_PREFIX):
        return None
    try:
        lat, lon, encoded = place_id[len(_PLACE_ID_PREFIX):].split("_", 2)
        label = base64.urlsafe_b64decode(encoded + "=" * (-len(encoded) % 4)).decode()
        return label, float(lat), float(lon)
    except (ValueError, UnicodeDecodeError):
        return None


def _parse_lat_lon(value):
    """(lat, lon) from a "lat,lon" string, or None."""
    try:
        lat, lon = (float(x) for x in value.split(","))
        return lat, lon
    except (ValueError, AttributeError):
        return None


def _centre_v2(req):
    """The rider's point in a Places API (New) autocomplete request: origin, else the
    centre of locationBias or locationRestriction, else None."""
    candidates = [req.get("origin")]
    for key in ("locationBias", "locationRestriction"):
        area = req.get(key)
        candidates.append(area.get("circle", {}).get("center") if isinstance(area, dict) else None)
    for point in candidates:
        try:
            return float(point["latitude"]), float(point["longitude"])
        except (KeyError, TypeError, ValueError):
            continue
    return None


def _search(text, centre):
    """[(place_id, label, meters or None)] for the rider's search: Photon's places
    near centre, else the fixed Bangalore places below so the rider always has a pick."""
    found = _photon_search(text, centre)
    if found:
        return [
            (_photon_place_id(label, lat, lon), label, round(_straight_meters(*centre, lat, lon)) if centre else None)
            for label, lat, lon in found
        ]
    return [(pid, name, None) for pid, name, _, _ in _matching_places(text)]


def _place_for_id(place_id):
    """(place_id, label, lat, lon) for a place id from _search."""
    photon = _place_from_photon_id(place_id)
    if photon:
        return (place_id, *photon)
    return _place_by_id(place_id)


# Fallback places when Photon gives nothing, with real Bangalore coordinates, so a
# picked pickup or drop gives a sensible route and fare.
_PLACES = [
    ("mock-blr-koramangala", "Koramangala, Bengaluru, Karnataka", 12.9352, 77.6245),
    ("mock-blr-indiranagar", "Indiranagar, Bengaluru, Karnataka", 12.9784, 77.6408),
    ("mock-blr-mg-road", "MG Road, Bengaluru, Karnataka", 12.9757, 77.6055),
    ("mock-blr-majestic", "Majestic Bus Stand, Bengaluru, Karnataka", 12.9767, 77.5713),
    ("mock-blr-whitefield", "Whitefield, Bengaluru, Karnataka", 12.9698, 77.7500),
    ("mock-blr-electronic-city", "Electronic City, Bengaluru, Karnataka", 12.8456, 77.6603),
    ("mock-blr-airport", "Kempegowda International Airport, Bengaluru, Karnataka", 13.1986, 77.7066),
]


def _matching_places(text):
    """Places whose name contains the typed text; all of them when none does,
    so the rider always has something to pick."""
    hits = [p for p in _PLACES if text and text.lower() in p[1].lower()]
    return hits or _PLACES


def _place_by_id(place_id):
    """The place with this id, or the first one for an id the mock never gave out."""
    return next((p for p in _PLACES if p[0] == place_id), _PLACES[0])


def _autocomplete(handler):
    """Classic GET place/autocomplete/json, around the request's origin or location."""
    qp = _qp(handler)
    inp = qp.get("input", [""])[0]
    centre = _parse_lat_lon(qp.get("origin", [""])[0]) or _parse_lat_lon(qp.get("location", [""])[0])
    predictions = []
    for pid, name, meters in _search(inp, centre):
        main, _, secondary = name.partition(", ")
        prediction = {
            "description": name,
            "matched_substrings": [],
            "place_id": pid,
            "reference": pid,
            "structured_formatting": {"main_text": main, "secondary_text": secondary},
            "terms": [{"offset": 0, "value": name}],
            "types": ["geocode"],
        }
        if meters is not None:
            prediction["distance_meters"] = meters
        predictions.append(prediction)
    return {"predictions": predictions, "status": "OK"}


def _autocomplete_v2(body):
    """Places API (New) POST places:autocomplete, used for the rider's pickup and drop search."""
    try:
        req = _json.loads(body or b"{}")
    except ValueError:
        req = {}
    if not isinstance(req, dict):
        req = {}
    suggestions = []
    for pid, name, meters in _search(str(req.get("input") or ""), _centre_v2(req)):
        prediction = {"placeId": pid, "text": {"text": name}, "types": ["geocode"]}
        if meters is not None:
            prediction["distanceMeters"] = meters
        suggestions.append({"placePrediction": prediction})
    return {"suggestions": suggestions}


def _place_details_v2(place_id):
    """Places API (New) GET places/{placeId}: the lat/lon of a picked place."""
    _, name, lat, lon = _place_for_id(place_id)
    return {"formattedAddress": name, "location": {"latitude": lat, "longitude": lon}, "addressComponents": []}


def _place_details(handler):
    """Classic GET place/details/json, the backend's fallback when the new API fails."""
    pid, name, lat, lon = _place_for_id(_qp(handler).get("place_id", [""])[0])
    return {
        "status": "OK",
        "result": {
            "formatted_address": name,
            "address_components": [],
            "geometry": {"location": {"lat": lat, "lng": lon}},
            "place_id": pid,
        },
    }


# Reverse geocoding (latlng → address) is answered by Photon's reverse search over OpenStreetMap: the real places,
# streets and areas at a point, as Google-style results (a named place first, then the street, the area, the city).
_REVERSE_CACHE = {}
_REVERSE_RADIUS_KM = 0.15
# OpenStreetMap kinds that are a place riders know (not a road, an area or an address)
_NOT_LANDMARK_KEYS = {"highway", "place", "boundary", "landuse", "building"}
_LANDMARK_VALUES = {
    "mall", "hospital", "clinic", "school", "college", "university", "place_of_worship", "temple", "church", "mosque",
    "park", "stadium", "bus_station", "station", "halt", "subway_entrance", "cinema",
    "townhall", "marketplace", "supermarket", "department_store", "hotel", "attraction", "museum", "lake", "garden",
}
_LANDMARK_WORDS = re.compile(r"\b(mall|hospital|college|university|school|temple|church|masjid|mosque|metro|station|"
                             r"tech ?park|it park|park|tower|stadium|lake|circle|junction|bus stand|depot|market)\b", re.I)


def _reverse_components(props):
    """Google address_components from a Photon feature's properties."""
    comps = []

    def add(name, types):
        if name and all(name != c["long_name"] for c in comps):
            comps.append({"long_name": name, "short_name": name, "types": types})

    if props.get("osm_key") not in _NOT_LANDMARK_KEYS and props.get("name"):
        # a landmark riders know (a mall, hospital, college, temple, park, station, tech park...); a small shop is
        # only a store
        known = props.get("osm_value") in _LANDMARK_VALUES or _LANDMARK_WORDS.search(props["name"])
        add(props["name"], ["point_of_interest", "establishment"] if known else ["store"])
    if props.get("osm_key") == "highway" and props.get("name"):
        add(props["name"], ["route"])
    add(props.get("street"), ["route"])
    add(props.get("locality"), ["sublocality_level_2", "sublocality", "political"])
    add(props.get("district"), ["sublocality_level_1", "sublocality", "political"])
    add(props.get("city"), ["locality", "political"])
    add(props.get("state"), ["administrative_area_level_1", "political"])
    add(props.get("postcode"), ["postal_code"])
    add(props.get("country"), ["country", "political"])
    return comps


def _photon_reverse(lat, lon):
    """Google geocode results for a point from Photon's reverse search, nearest first; [] when Photon fails."""
    key = (round(lat, 5), round(lon, 5))
    if key in _REVERSE_CACHE:
        return _REVERSE_CACHE[key]
    params = {"lat": lat, "lon": lon, "limit": 5, "radius": _REVERSE_RADIUS_KM, "lang": "en"}
    req = urllib.request.Request(f"{_PHOTON_URL}/reverse?{urlencode(params)}", headers={"User-Agent": _USER_AGENT})
    features = []
    for _attempt in range(2):
        try:
            with urllib.request.urlopen(req, timeout=_PHOTON_TIMEOUT_S * 2) as resp:
                features = _json.loads(resp.read()).get("features", [])
            break
        except Exception:
            features = []
    results = []
    for f in features:
        flon, flat = f["geometry"]["coordinates"][:2]
        props = f.get("properties", {})
        comps = _reverse_components(props)
        if not comps:
            continue
        results.append(
            {
                "address_components": comps,
                "formatted_address": ", ".join(c["long_name"] for c in comps if "postal_code" not in c["types"]),
                "geometry": {"location": {"lat": float(flat), "lng": float(flon)}, "location_type": "APPROXIMATE"},
                "place_id": _photon_place_id(_photon_label(props) or f"{flat},{flon}", float(flat), float(flon)),
                "types": ["point_of_interest"] if comps[0]["types"][0] == "point_of_interest" else ["street_address"],
            }
        )
    if results:
        _REVERSE_CACHE[key] = results
    return results


def _geocode(handler):
    """Geocoding API. place_id (a place picked from search) → that place, as real Google
    answers; latlng (map pin / GPS) → the real address there (Photon reverse); neither → the default point."""
    qp = _qp(handler)
    place_id = qp.get("place_id", [""])[0]
    if place_id:
        pid, address, lat, lon = _place_for_id(place_id)
    else:
        lat, lon = _parse_lat_lon(qp.get("latlng", [""])[0]) or (12.97, 77.59)
        real = _photon_reverse(lat, lon)
        if real:
            return {"results": real, "status": "OK"}
        # Photon unreachable: the point itself, with no made-up area or city
        return {
            "results": [
                {
                    "address_components": [{"long_name": "India", "short_name": "IN", "types": ["country"]}],
                    "formatted_address": f"{lat:.5f}, {lon:.5f}",
                    "geometry": {"location": {"lat": lat, "lng": lon}, "location_type": "APPROXIMATE"},
                    "place_id": f"{lat:.6f}_{lon:.6f}",
                    "types": ["street_address"],
                }
            ],
            "status": "OK",
        }
    return {
        "results": [
            {
                "address_components": [
                    {"long_name": "Mock Area", "short_name": "Mock", "types": ["sublocality"]},
                    {"long_name": "Mock City", "short_name": "Mock", "types": ["locality"]},
                    {"long_name": "Mock State", "short_name": "MS", "types": ["administrative_area_level_1"]},
                    {"long_name": "India", "short_name": "IN", "types": ["country"]},
                ],
                "formatted_address": address,
                "geometry": {"location": {"lat": lat, "lng": lon}, "location_type": "APPROXIMATE"},
                "place_id": pid,
                "types": ["street_address"],
            }
        ],
        "status": "OK",
    }


def _v2_components(comps):
    """Geocoding v4 addressComponents from legacy address_components."""
    return [{"longText": c["long_name"], "shortText": c["short_name"], "types": c["types"]} for c in comps]


def _destination_of(result):
    """A Geocoding v4 destination (what POST /v4/geocode/destinations returns) from a legacy geocode result."""
    comps = result["address_components"]
    loc = result["geometry"]["location"]
    name = next((c["long_name"] for c in comps if "point_of_interest" in c["types"] or "store" in c["types"] or "route" in c["types"]), None)
    return {
        "primary": {
            "place": f"places/{result['place_id']}",
            "displayName": {"text": name or result["formatted_address"], "languageCode": "en"},
            "primaryType": result["types"][0] if result.get("types") else "street_address",
            "types": result.get("types") or ["street_address"],
            "formattedAddress": result["formatted_address"],
            "addressComponents": _v2_components(comps),
            "structureType": "POINT",
            "location": {"latitude": loc["lat"], "longitude": loc["lng"]},
        },
        "containingPlaces": [],
        "subDestinations": [],
        "entrances": [],
        "navigationPoints": [],
        "landmarks": [],
    }


def _nearest_known_place(lat, lon):
    """Photon unreachable: the nearest of the mock's own places when it is within a few km (the home screen then shows
    an area name, not bare coordinates), else the point itself with no made-up area."""
    near = min(_PLACES, key=lambda p: _straight_meters(lat, lon, p[2], p[3]))
    if _straight_meters(lat, lon, near[2], near[3]) <= 5000:
        area, rest = near[1].split(",", 1) if "," in near[1] else (near[1], "")
        comps = [{"long_name": area.strip(), "short_name": area.strip(), "types": ["sublocality_level_1", "sublocality", "political"]}]
        for i, part in enumerate(x.strip() for x in rest.split(",") if x.strip()):
            comps.append({"long_name": part, "short_name": part, "types": [["locality", "political"], ["administrative_area_level_1", "political"]][min(i, 1)]})
        comps.append({"long_name": "India", "short_name": "IN", "types": ["country", "political"]})
        return {
            "address_components": comps,
            "formatted_address": near[1],
            "geometry": {"location": {"lat": lat, "lng": lon}, "location_type": "APPROXIMATE"},
            "place_id": f"{lat:.6f}_{lon:.6f}",
            "types": ["street_address"],
        }
    return {
        "address_components": [{"long_name": "India", "short_name": "IN", "types": ["country"]}],
        "formatted_address": f"{lat:.5f}, {lon:.5f}",
        "geometry": {"location": {"lat": lat, "lng": lon}, "location_type": "APPROXIMATE"},
        "place_id": f"{lat:.6f}_{lon:.6f}",
        "types": ["street_address"],
    }


def _geocode_destinations(body):
    """Geocoding API v4, POST /v4/geocode/destinations (the rider app's SearchDestinations). locationQuery (a map pin
    or GPS fix) → the real address there (Photon reverse); place (a picked place) → that place; addressQuery → the
    matching places of the search index."""
    try:
        req = _json.loads(body.decode("utf-8") if isinstance(body, bytes) else (body or "{}"))
    except (ValueError, AttributeError):
        req = {}
    results = []
    loc = (req.get("locationQuery") or {}).get("location") or {}
    if "latitude" in loc and "longitude" in loc:
        lat, lon = float(loc["latitude"]), float(loc["longitude"])
        results = _photon_reverse(lat, lon) or [_nearest_known_place(lat, lon)]
    elif req.get("place"):
        pid, address, lat, lon = _place_for_id(req["place"].split("/", 1)[-1])
        results = [
            {
                "address_components": [{"long_name": address, "short_name": address, "types": ["point_of_interest", "establishment"]}, {"long_name": "India", "short_name": "IN", "types": ["country"]}],
                "formatted_address": address,
                "geometry": {"location": {"lat": lat, "lng": lon}, "location_type": "APPROXIMATE"},
                "place_id": pid,
                "types": ["point_of_interest"],
            }
        ]
    else:
        aq = req.get("addressQuery") or {}
        text = aq.get("addressQuery") or " ".join((aq.get("address") or {}).get("addressLines") or [])
        for place in _matching_places(text)[:5]:
            pid, address, lat, lon = place
            results.append(
                {
                    "address_components": [{"long_name": address, "short_name": address, "types": ["point_of_interest", "establishment"]}, {"long_name": "India", "short_name": "IN", "types": ["country"]}],
                    "formatted_address": address,
                    "geometry": {"location": {"lat": lat, "lng": lon}, "location_type": "APPROXIMATE"},
                    "place_id": pid,
                    "types": ["point_of_interest"],
                }
            )
    return {"destinations": [_destination_of(r) for r in results]}


def _snap_to_road(handler):
    qp = _qp(handler)
    raw = qp.get("path", [""])[0]
    pts = []
    for chunk in raw.split("|"):
        try:
            lat, lon = chunk.split(",")
            pts.append({"latitude": float(lat), "longitude": float(lon)})
        except (ValueError, AttributeError):
            continue
    if not pts:
        pts = [{"latitude": 12.97, "longitude": 77.59}]
    # No warningMessage key: the kernel's snapToRoad treats any warningMessage (even "")
    # as a failure, which fails every ride's distance calculation once OSRM match falls back here.
    return {
        "snappedPoints": [
            {"location": p, "originalIndex": i, "placeId": "mock_place_id"}
            for i, p in enumerate(pts)
        ],
    }


def _waypoint_lat_lon(waypoint):
    """(lat, lon) of a Routes API v2 waypoint ({"location": {"latLng": {...}}}), or None."""
    try:
        ll = waypoint["location"]["latLng"]
        return float(ll["latitude"]), float(ll["longitude"])
    except (KeyError, TypeError, ValueError):
        return None


def _compute_routes(body):
    """Google Routes API v2 (POST /directions/v2:computeRoutes). Response shape differs
    entirely from the classic Directions API — LTS/driver-app consume distanceMeters,
    duration and polyline.encodedPolyline. Distance and line follow the request's
    origin and destination, like _directions."""
    try:
        req = _json.loads(body or b"{}")
    except ValueError:
        req = {}
    origin = _waypoint_lat_lon(req.get("origin")) if isinstance(req, dict) else None
    destination = _waypoint_lat_lon(req.get("destination")) if isinstance(req, dict) else None
    # one leg per stretch: origin, each intermediate waypoint in order, destination (the rider-app's RouteV2
    # decoder requires legs and viewport; the shuttle planner reads each leg's distance and duration)
    points = [origin] + [p for p in map(_waypoint_lat_lon, (req.get("intermediates") or []) if isinstance(req, dict) else []) if p] + [destination] if origin and destination else [(12.97, 77.59), (12.97, 77.59)]
    legs = []
    for (lat1, lon1), (lat2, lon2) in zip(points, points[1:]):
        meters, seconds = _road_estimate(f"{lat1},{lon1}", f"{lat2},{lon2}")
        legs.append(
            {
                "distanceMeters": meters,
                "duration": f"{seconds}s",
                "staticDuration": f"{seconds}s",
                "startLocation": {"latLng": {"latitude": lat1, "longitude": lon1}},
                "endLocation": {"latLng": {"latitude": lat2, "longitude": lon2}},
                "polyline": {"encodedPolyline": _straight_polyline(lat1, lon1, lat2, lon2)},
                "steps": [],
            }
        )
    meters = sum(l["distanceMeters"] for l in legs)
    seconds = sum(int(l["duration"][:-1]) for l in legs)
    lats = [lat for lat, _ in points]
    lons = [lon for _, lon in points]
    return {
        "routes": [
            {
                "legs": legs,
                "viewport": {
                    "low": {"latitude": min(lats), "longitude": min(lons)},
                    "high": {"latitude": max(lats), "longitude": max(lons)},
                },
                "distanceMeters": meters,
                "duration": f"{seconds}s",
                "staticDuration": f"{seconds}s",
                "polyline": {"encodedPolyline": _straight_polyline(points[0][0], points[0][1], points[-1][0], points[-1][1])},
            }
        ]
    }


def handle(handler, path, body):
    if handler.command == "GET" and (path.endswith("/maps") or path.endswith("/maps/") or path.endswith("/health")):
        return handler._json({"status": "UP", "service": "mock-google"})

    # Google OAuth2 token endpoint — the Haskell mock-google served this at
    # :8019/token for the FCM client's service-account auth. Seeded
    # service-configs still point there (now a legacy port of this server).
    if "/token" in path:
        return handler._json(
            {"access_token": "mock-google-oauth-token", "expires_in": 3599, "token_type": "Bearer"}
        )

    if "computeRoutes" in path or "/directions/v2" in path:
        return handler._json(_compute_routes(body))
    if "/distancematrix" in path:
        return handler._json(_distance_matrix(handler))
    if "/directions" in path:
        return handler._json(_directions(handler))
    if ":autocomplete" in path:
        return handler._json(_autocomplete_v2(body))
    if "/places/" in path:
        return handler._json(_place_details_v2(urlparse(path).path.rstrip("/").rsplit("/", 1)[-1]))
    if "/place/details" in path:
        return handler._json(_place_details(handler))
    if "/place/autocomplete" in path:
        return handler._json(_autocomplete(handler))
    if "/geocode/destinations" in path:
        return handler._json(_geocode_destinations(body))
    if "/geocode" in path:
        return handler._json(_geocode(handler))
    if "/snapToRoads" in path or "/roads" in path:
        return handler._json(_snap_to_road(handler))

    return handler._json({"status": "ZERO_RESULTS", "results": [], "mock": True, "path": path})
