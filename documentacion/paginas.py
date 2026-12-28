"""Página en la que cae cada destino interno del PDF."""
import json, sys, urllib.parse
from pypdf import PdfReader
r = PdfReader(sys.argv[1])
print(json.dumps({urllib.parse.unquote(k.lstrip("/")): r.get_destination_page_number(d) + 1 for k, d in r.named_destinations.items()}))
