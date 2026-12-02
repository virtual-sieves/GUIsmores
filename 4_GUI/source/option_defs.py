# Single source for the Model_options dropdowns: every Model, its Parameters, units, choices and a plain definition.
# Names are the R argument names the wrappers accept (checked against the R option tables by gui/test/options_sync_test.py).
U_DEPTH = ["cm", "mm"]; U_RATE = ["yr/cm", "yr/mm"]; U_YEARS = ["yr"]; U_COUNT = ["", "iterations"]; U_NONE = [""]; U_DRAWS = ["", "draws"]; U_P = ["", "p-value"]
YN = ["Yes", "No"]
def P(name, definition, units=None, default="", choices=None, req=False, hint=""):
    return dict(name=name, definition=definition, units=units if units is not None else U_NONE, default=default, choices=choices or [], req=req, hint=hint)

BACON = [
    P("thick", "Thickness of the sections the core is divided into for the model (Bacon's thick). Smaller = more detail but slower.", U_DEPTH, "5 cm", hint="positive number"),
    P("acc.shape", "Shape of the gamma prior for the sediment accumulation rate (acc.shape). Higher = the prior is tighter around its mean.", U_NONE, "1.5", hint="positive number"),
    P("acc.mean", "Mean of the accumulation-rate prior, in years per cm (acc.mean). Use your best guess for how fast the sediment built up.", U_RATE, "20 yr/cm", hint="positive number"),
    P("mem.strength", "Strength of the memory prior (mem.strength): how strongly the accumulation rate of one section depends on the one above. Higher = stronger.", U_NONE, "10", hint="positive number"),
    P("mem.mean", "Mean of the memory prior (mem.mean), between 0 and 1: the typical correlation between neighboring sections.", U_NONE, "0.5", hint="between 0 and 1"),
    P("hiatus.mean", "Mean length of the gap at a hiatus, in years (only used when the Structure sheet has a Hiatus row).", U_YEARS, "1000 yr", hint="positive number"),
    P("hiatus.shape", "Shape of the prior for the gap length at a hiatus (only used when the Structure sheet has a Hiatus row).", U_NONE, "0.5", hint="positive number"),
    P("ssize", "Number of MCMC iterations kept (ssize). 2000 or more for real work; at least 100.", U_COUNT, "4000", hint="whole number, 100 or more"),
    P("burnin", "Number of early iterations thrown away while the chain settles (burnin).", U_COUNT, "min(500, ssize)", hint="whole number, 0 or more"),
    P("seed", "Random seed. A whole number makes the run repeatable; blank = one is generated and written to Run info.", U_NONE, "generated", hint="whole number, 1 or more"),
]
PLUM = [
    P("thick", "Thickness of the model sections (thick). Smaller = more detail but slower.", U_DEPTH, "1 cm", hint="positive number"),
    P("acc.shape", "Shape of the accumulation-rate prior (acc.shape).", U_NONE, "1.5", hint="positive number"),
    P("acc.mean", "Mean of the accumulation-rate prior, years per cm (acc.mean).", U_RATE, "10 yr/cm", hint="positive number"),
    P("mem.strength", "Strength of the memory prior (mem.strength).", U_NONE, "10", hint="positive number"),
    P("mem.mean", "Mean of the memory prior (mem.mean), between 0 and 1.", U_NONE, "0.5", hint="between 0 and 1"),
    P("phi.shape", "Prior shape of the Pb-210 influx phi (phi.shape).", U_NONE, "2", hint="positive number"),
    P("phi.mean", "Prior mean of the Pb-210 influx phi (phi.mean).", U_NONE, "50", hint="positive number"),
    P("s.shape", "Prior shape of the supported Pb-210 (s.shape).", U_NONE, "5", hint="positive number"),
    P("s.mean", "Prior mean of the supported Pb-210, in Bq/kg (s.mean).", U_NONE, "10", hint="positive number"),
    P("Al", "Smallest unsupported activity that can be told apart from zero (Al).", U_NONE, "0.1", hint="positive number"),
    P("hiatus.max", "Maximum hiatus length, uniform prior, in years (only used when the Structure sheet has a Hiatus row).", U_YEARS, "10000 yr", hint="positive number"),
    P("ssize", "Number of MCMC iterations kept (ssize).", U_COUNT, "4000", hint="whole number, 100 or more"),
    P("burnin", "Number of early iterations thrown away (burnin).", U_COUNT, "min(500, ssize)", hint="whole number, 0 or more"),
    P("seed", "Random seed; blank = generated and written to Run info.", U_NONE, "generated", hint="whole number, 1 or more"),
]
CLAM_TYPES = ["interpolation", "polynomial", "cubic spline", "smooth spline", "loess"]
OPTION_DEFS = [
    dict(model="clam", tool="clam", r="clam::clam", params=[
        P("type", "REQUIRED, no default. The kind of age-depth curve: interpolation (straight lines between dates), polynomial, cubic spline, smooth spline or loess. Numbers 1 to 5 are also accepted.", U_NONE, "(none: you must choose)", CLAM_TYPES, True),
        P("smooth", "Smoothness. Polynomial: the degree (1 = straight line, 2 = quadratic...). Smooth spline: spar (clam default 0.3, larger = smoother). Loess: span (clam default 0.75, larger = smoother). Not allowed for interpolation or cubic spline.", U_NONE, "clam's own default for the type", hint="number"),
        P("its", "Number of random iterations used to build the confidence ranges (its).", U_COUNT, "clam's default", hint="whole number, 100 or more"),
        P("seed", "Random seed (whole number, 1 or more). Blank = generated and written to Run info.", U_NONE, "generated", hint="whole number, 1 or more")]),
    dict(model="Bacon", tool="Bacon", r="rbacon::Bacon", params=BACON),
    dict(model="rplum", tool="rplum", r="rplum::Plum", params=PLUM),
    dict(model="coffee (strat)", tool="coffee (strat)", r="coffee::coffee", params=[
        P("its", "Number of MCMC iterations (its). At least 1000; 20000 or more for real work.", U_COUNT, "50000", hint="whole number, 1000 or more"),
        P("burnin", "Stored iterations removed at the start (burnin).", U_COUNT, "100", hint="whole number, 0 or more"),
        P("thinning", "Keep one stored iteration in every 'thinning'. Blank = coffee works it out from the chain's autocorrelation.", U_COUNT, "worked out by coffee", hint="whole number, 1 or more"),
        P("seed", "Random seed; blank = generated and written to Run info.", U_NONE, "generated", hint="whole number, 1 or more")]),
    dict(model="coffee (rings)", tool="coffee (rings)", r="coffee::rings", params=[
        P("age.steps", "Calendar-year step of the grid on which the match is calculated (age.steps).", U_YEARS, "1 yr", hint="positive number"),
        P("cutoff", "Probabilities below this are dropped from the result (cutoff).", U_NONE, "0.000001", hint="positive number"),
        P("times", "How many standard deviations around the dates the calibration curve is searched (times).", U_NONE, "3", hint="positive number")]),
    dict(model="Calibrate", tool="tool Calibrate", r="rice::caldist / rintcal", params=[
        P("figure_layout", "How the calibrated dates are drawn: all on one shared age axis, or one small panel per date.", U_NONE, "shared axis", ["shared axis", "one panel per date"])]),
    dict(model="Pool", tool="tool Pool", r="calculated by the tool", params=[
        P("threshold", "Chi-square p-value below which the dates are called inconsistent (not the same age).", U_P, "0.05", hint="between 0 and 1")]),
    dict(model="Weighted mean", tool="tool Weighted mean", r="calculated by the tool", params=[
        P("threshold", "Chi-square p-value below which the dates are called inconsistent (not the same age).", U_P, "0.05", hint="between 0 and 1")]),
    dict(model="Combine as one", tool="tool Combine as one", r="rice::combine / calibration", params=[
        P("threshold", "Chi-square p-value below which the dates are called inconsistent (not the same age).", U_P, "0.05", hint="between 0 and 1")]),
    dict(model="Contaminate", tool="tool Contaminate", r="rice::contaminate", params=[
        P("monte_carlo", "REQUIRED. Yes = rice's Monte Carlo (the uncertainties come from random draws). No = the plain formula, calculated by the tool.", U_NONE, "(none: you must choose)", YN, True),
        P("iterations", "Number of Monte Carlo draws. Required when monte_carlo = Yes.", U_DRAWS, "(none)", req=False, hint="whole number, 100 or more"),
        P("seed", "A whole number makes the draws repeatable; the word none = different every run. Required when monte_carlo = Yes.", U_NONE, "(none)", hint="whole number, or none")]),
    dict(model="Muck", tool="tool Muck", r="rice::muck", params=[
        P("monte_carlo", "REQUIRED. Yes = rice's Monte Carlo. No = the plain formula, calculated by the tool.", U_NONE, "(none: you must choose)", YN, True),
        P("iterations", "Number of Monte Carlo draws. Required when monte_carlo = Yes.", U_DRAWS, "(none)", hint="whole number, 100 or more"),
        P("seed", "A whole number makes the draws repeatable; the word none = different every run. Required when monte_carlo = Yes.", U_NONE, "(none)", hint="whole number, or none")]),
    dict(model="Push normal", tool="tool Push normal", r="rice::push.normal", params=[
        P("draws", "REQUIRED. Number of random draws per date.", U_DRAWS, "(none: you must set it)", None, True, "whole number, 1000 or more"),
        P("seed", "REQUIRED. A whole number makes the run repeatable; the word none = different every run.", U_NONE, "(none: you must set it)", None, True, "whole number, or none")]),
    dict(model="Sim date", tool="tool Sim date", r="rice::sim.date", params=[
        P("seed", "REQUIRED. A whole number makes the simulated dates repeatable (row k uses seed + k - 1); the word none = different dates every run.", U_NONE, "(none: you must set it)", None, True, "whole number, or none"),
        P("scatter", "1 = draw the dates with their full uncertainty; 0 = no scatter (the expected age).", U_NONE, "1", hint="0 or more"),
        P("error_multiplier", "Multiplies the laboratory error before simulating. 1 = the laboratory error as given.", U_NONE, "1", hint="above 0"),
        P("curve_error", "Yes = the calibration curve's own uncertainty is included. No = the curve is treated as exact.", U_NONE, "Yes", YN)]),
]
OPT_COL_NOTES = {
    "Model": "Which model or tool the row is for. Pick from the list (the Parameter list then shows that model's options).",
    "Parameter": "The option's name, as the R package spells it. Pick from the list; the definition is shown under the table.",
    "Value": "The value to use. A pick-list appears when the choices are fixed (for example Yes/No); otherwise type a number.",
    "Unit": "Only for values that carry a unit (cm or mm for thick, yr/cm for acc.mean, ...). Pick from the list; leave blank when the parameter has no unit.",
    "Notes": "Optional free text (your own comment).",
}
MODEL_NAMES = [m["model"] for m in OPTION_DEFS]
