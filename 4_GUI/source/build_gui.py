#!/usr/bin/env python3
"""Build one self-contained gui.html from schema.json, ExcelJS, core.js, ui.js and style.css."""
import json, sys, os, datetime
here = os.path.dirname(os.path.abspath(__file__))
out = sys.argv[1] if len(sys.argv) > 1 else os.path.join(here, 'gui.html')
rd = lambda n: open(os.path.join(here, n), encoding='utf-8').read()
safe = lambda s: s.replace('</script', '<\\/script').replace('<!--', '<\\!--')
schema = json.dumps(json.load(open(os.path.join(here, 'schema.json'), encoding='utf-8')), ensure_ascii=False, separators=(',', ':'))
examples = open(os.path.join(here, 'examples.json'), encoding='utf-8').read()
license = ("ExcelJS 4.4.0 (c) Guyon Roche and contributors, MIT license, https://github.com/exceljs/exceljs - bundled below for reading and "
           "writing .xlsx files offline. GUIsmores prototype v0.1.")
html = f"""<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>GUIsmores</title>
<!-- {license} -->
<style>{rd('style.css')}</style></head>
<body><div id="app"><noscript>This page needs JavaScript.</noscript></div>
<script>window.SCHEMA={safe(schema)};window.EXAMPLES={safe(examples)};window.RGUI_BUILD='{datetime.datetime.utcnow().strftime('%Y%m%d-%H%M')}';</script>
<script>/* {license} */
{safe(rd('exceljs.min.js'))}
</script>
<script>{safe(rd('core.js'))}</script>
<script>{safe(rd('ui.js').replace('/*@@VIEWER@@*/', rd('viewer.js')))}</script>
</body></html>
"""
open(out, 'w', encoding='utf-8').write(html)
print(out, len(html) // 1024, 'KB')
