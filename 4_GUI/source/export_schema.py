# Exports the workbook layout used by build_contract.py (the single source of truth) as schema.json for the HTML GUI.
import sys, json, os, tempfile
sys.path.insert(0, '/home/claude/contract')
import build_contract as bc

sheets = {}; order = []; lists_seen = {}; readme = {}; settings = {}
orig_generic = bc.generic_sheet; orig_listval = bc.add_list_validation; orig_readme = bc.readme_sheet; orig_si = bc.settings_items
cur = {'name': None}
def rec_list(ws, col_letter, values, first=2, last=500, msg=None):
    lists_seen.setdefault(ws.title, {}).setdefault(col_letter, list(values))
    return orig_listval(ws, col_letter, values, first, last, msg)
def rec_generic(wb, name, cols, rows, lists):
    if name not in sheets:
        sheets[name] = {'cols': [dict(name=c[0], req=bool(c[1]), width=c[2], note=c[3]) for c in cols], 'lists': {k: list(v) for k, v in lists.items()}}; order.append(name)
    return orig_generic(wb, name, cols, rows, lists)
def rec_readme(wb, title, intro, info):
    if not readme: readme.update(intro=list(intro), info=[(s, t) for s, c, t in info])
    return orig_readme(wb, title, intro, info)
def rec_si(*a, **k):
    r = orig_si(*a, **k)
    if not settings: settings['items'] = [list(x) for x in r]
    return r
bc.add_list_validation = rec_list; bc.generic_sheet = rec_generic; bc.readme_sheet = rec_readme; bc.settings_items = rec_si
tmp = tempfile.mkdtemp(); bc.main(tmp)

# Dates / Structure / Model_options are built by dedicated functions: add them in the workbook order
def cols_of(c): return [dict(name=x[0], req=bool(x[1]), width=x[2], note=x[3]) for x in c]
letters = {}
def lettered(cols, d):  # map column letter -> column name
    from openpyxl.utils import get_column_letter
    return {get_column_letter(i + 1): c[0] for i, c in enumerate(cols)}
dl = lettered(bc.DATES_COLS, None)
dates_lists = {dl[k]: v for k, v in lists_seen.get('Dates', {}).items()}
struct = {'cols': cols_of(bc.STRUCT_COLS), 'lists': {'Type': ['Hiatus', 'Boundary', 'Slump']}}
base = {'Dates': {'cols': cols_of(bc.DATES_COLS), 'lists': dates_lists}, 'Structure': struct, 'Model_options': {'cols': cols_of(bc.OPT_COLS), 'lists': {'Model': list(bc.MODEL_NAMES)}}}
for k in ['Dates', 'Structure', 'Model_options']:
    sheets[k] = base[k]
full_order = ['Dates', 'Structure', 'Model_options'] + [n for n in order]

out = dict(schema=bc.SCHEMA, order=full_order, sheets=sheets, settings=settings['items'], readme=readme,
           fig=dict(presets=bc.FIG_PRESETS, bg=bc.FIG_BG, fonts=bc.FIG_FONTS, sizes=bc.FIG_SIZES, shapes=bc.FIG_SHAPES, dpis=bc.FIG_DPIS, legends=bc.FIG_LEGENDS, ticks=bc.FIG_TICKS, minor=bc.FIG_MINOR, grid=bc.FIG_GRID, native=bc.FIG_NATIVE, orient=bc.FIG_ORIENT, panels=bc.FIG_PANELS, layout=bc.FIG_LAYOUT, axkeys=bc.FIG_AXKEYS),
           options=bc.OPTION_DEFS,
           lists=dict(AGE_TYPES=bc.AGE_TYPES, MATERIALS=bc.MATERIALS, CURVES=bc.CURVES, FEEDING=bc.FEEDING, POSTBOMB=bc.POSTBOMB, YESNO=bc.YESNO, AGE_BASIS=bc.AGE_BASIS))
json.dump(out, open('/home/claude/gui/schema.json', 'w'), indent=1)
print(len(full_order), 'sheets;', len(settings['items']), 'settings; Dates lists:', list(dates_lists.items())[:2])
for n in full_order: print(' ', n, len(sheets[n]['cols']), list(sheets[n]['lists']))
