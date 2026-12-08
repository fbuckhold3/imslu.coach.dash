# imslu.coach.dash — Coaching Dashboard

Shiny app for faculty coaches and second reviewers. Each coach reviews their
assigned residents for the current period and writes the coach review back to
RDM. It's one stage of the resident review pipeline: self-eval gate → coach →
second reviewer → CCC.

Shared rules (tokens, renv, deployment, test vs prod) are in `../CLAUDE.md`
and the global CLAUDE.md. This file covers only what's specific to this app.
The original 2025 design spec is in `docs/design_spec_2025.md`. It's useful
for intent, but it's out of date: it describes a "Phase 2 in progress" app.

_Last rewritten 2026-12-01 at main `eb10bff`._

---

## Running it

- Preview configs live in `../.claude/launch.json`:
  - `imslu.coach.dash` (port 3840) is the normal access-code login.
  - `imslu.coach.dash.bypass` (port 3841) sets `BYPASS_LOGIN=true`.
- **Gotcha:** a project-local `.Renviron` *replaces* `~/.Renviron` rather
  than merging with it. If you add one, the app loses `RDM_TOKEN`.
- The app only reads `RDM_TOKEN`, so there is no built-in TEST switch. To run
  against TEST, launch it with `RDM_TOKEN` set to the TEST token from a
  scratch launcher. Never edit the code to point at TEST. Ask Fred which
  environment to use before any run that writes.
- The REDCap URL is hardcoded in `REDCAP_CONFIG` (`R/globals.R`). It does
  not read `REDCAP_URL`.
- Env vars: `RDM_TOKEN`, `ACCESS_CODE` (shared code),
  `FAC_TOKEN` (personal codes), `BYPASS_LOGIN`, `DEV_COACH`,
  `CONNECT_SERVER`/`CONNECT_API_KEY`/`PIN_NAME` (cached milestone medians).
- Tests: `tests/testthat/test-coach_context.R` (period/context logic) and
  `tests/manual/smoke_pass1_modules.R`.

## Architecture

- `app.R`:
  - Startup runs in two phases. Phase 1 (`load_coach_phase1()`, ~2–4 s)
    loads residents, the dictionary and the cached medians. Phase 2
    (`load_coaching_data()`, per_form loader, ~4 s) runs once in a `future`
    worker and is shared across sessions through `server_state`; sessions
    poll it.
  - The UI is a `roundsui::roundsui_page` shell ("Ward Notes"). The server
    routes on `app_state$current_view`: login → coach_select →
    resident_table → review. The review UI is **rebuilt each time a review
    is opened**.
- `R/globals.R`: libraries, `REDCAP_CONFIG`, the period helpers, the loaders,
  the completion checks (`check_*_complete`), `get_form_data_for_period`, and
  the `source()` list for every live file.
- `R/modules/`: live Shiny modules.
  - `mod_review_interface.R` is the accordion host and owns the coach
    review submit. Section modules: `mod_wellness`, `mod_evaluations`,
    `mod_learning`, `mod_scholarship`, `mod_career`, `mod_milestones` +
    `mod_milestone_entry`, `mod_goals`, `mod_ilp_summary`, `mod_grad_plan`,
    `mod_intern_intro`, `mod_summary`.
  - Two-form split (2026-11-17): coach review = **Evaluation & ILP**
    (milestones, ILP, completion; the second reviewer reads it) +
    **Touch-base** (`mod_touch_base`: wellness, scholarship, career, ILP
    check-in). Each form writes only its own fields. `mod_roadmap` is the
    roadmap view.
  - Other modules: `mod_second_review`, `mod_interim_note` (writes
    `coach_interim`), `mod_gate_override`, `mod_login`, `mod_coach_select`,
    `mod_resident_table`.
- `R/helpers/`:
  - `section_shell.R`: `coach_note_ui()`/`coach_note_server()` render coach
    textareas server-side, pre-filled from saved data.
  - `coach_context.R`/`coach_context_ui.R`: period-canonical context, CCC
    banner, previous notes.
  - `faculty_access.R`: per-coach login.
- **Dead code. Don't use it as a guide, and don't delete it without asking:**
  `R/intern_intro_module.R`, `R/helpers/step_creators.R`,
  `R/helpers/data_retrievers.R`, `R/server_components/*`,
  `intro_app_backgup.R`. These are left over from an older wizard
  architecture and nothing in the live server calls them.

## Login / access

- The shared `ACCESS_CODE` gets the coach picker (any coach's residents).
- A personal FAC code works like this:
  - A regular coach sees only their own residents.
  - Leadership gets the picker. Leadership means FAC `fac_med_ed` code 3
    (APD) or 8 (Core IM PD).
- FAC is re-read every few minutes, so code changes take effect without a
  redeploy. If FAC is down, the shared code still works.
- RDM `coach`/`second_rev` values are last names only. The FAC→RDM match
  depends on that.
- Codes are never logged. Never print `.Renviron` values.

## Traps that have bitten before

1. **Two period numbering schemes.**
   - Locally (`PERIOD_NAMES`, `get_period_number()`), Entering
     Residency = **0**. REDCap/gmed use **7**. Periods 1–6 agree.
   - Translate only at the write boundary: write `7` to REDCap, never `0`.
2. **Named integers.** `get_period_number()` returns a named integer, so
   always compare with `identical(as.integer(x), 0L)`.
3. **Period labels differ by field.**
   - `coach_period`/`second_period`/`ccc_session` call 7 "Intern Intro",
     where `s_e_period` calls it "Entering Residency".
   - Graduation is code 6, and `coach_period` 8 = Interim.
   - `load_coaching_data()` normalizes these to canonical names after
     translating. Compare canonical names, never raw labels.
4. **Intern-intro completeness** comes from `coach_summary`, because the
   intro never writes `coach_ilp_final`.
5. **Module servers live for the whole login.** The review UI is rebuilt per
   resident, but module servers are not. Any module that holds state (like
   `gmed::mod_miles_rating_server`) must reset when the resident changes;
   the rating module gets `reset_key = record_id` for this. Without it, one
   resident's milestone ratings showed up on the next (Dec 2026).
6. **Pre-fill textareas server-side.** Don't use `updateTextAreaInput`: the
   router rebuilds the review UI on every open, so updates get dropped and
   reopened reviews show blank. Use `coach_note_*` from `section_shell.R`.
7. **Repeating instruments.** Every write needs the correct
   `redcap_repeat_instrument` + `redcap_repeat_instance`. A wrong instance
   silently overwrites another review.
8. **Bootstrap 5.** Badge classes are `text-bg-*`, not BS4 `badge-*`.
9. **Fonts.** Don't pass `base_font = "Inter"` to roundsui: it drops the
   fallback stack, so machines without Inter render a serif.
10. **Reopening a submitted Evaluation & ILP.** Once it's in, the form
    picker becomes a notice ("submitted on …") with *Continue to
    touch-base* / *Edit the submitted evaluation* (confirm modal, warns if
    the second review is done). Resubmitting writes the same coach_rev /
    milestone_entry instance. Every field in the submit payload is written
    as-is, blanks included, so any field the eval form submits must be
    pre-filled on reopen, or a resubmit erases it. `coach_mile_goal`
    bit us here (Dec 2026); `mod_goals.R` now keeps the pre-Nov-2026
    general comment.
11. **Preparedness labels** (`s_e_prep_*`) are hardcoded to match ind.dash's
    `.PREP_LABELS`/`.PREP_SCALE`. The RDM dictionary labels are off by one.
    Keep the two apps in sync.

## Dependencies & deploy

- Pinned by GitHub SHA in `renv.lock` **and** `manifest.json`: gmed
  0.0.7 (`ffaafe1`, branch `miles-rating-reset`), reviewkit 0.3.2
  (`bac603b`), amiontools 0.2.1 (`e7336d9`), roundsui (`61b1e2e`),
  iteviz 0.1.0 (`8eb97af`).
- After a re-pin, run `rsconnect::writeManifest()` as well. Connect installs
  from the manifest.
  - Re-pin recipe: a scratch library holding exactly the lockfile's GitHub
    pins, then `renv::record()`, then `writeManifest()` run with
    `R_LIBS=<scratch lib>`.
- Pushing to `main` deploys to Connect Cloud. Fred handles deploys, so ask
  before pushing.
- The dependency runs one way: changes in gmed/reviewkit affect this app
  only once it's re-pinned.

## Current state / open items (as of 2026-12-01)

- Deploy of `eb10bff` (per-coach codes) not yet confirmed on Connect.
- A full Evaluation & ILP save with per-goal notes, and a Touch-base save,
  have not been tested on TEST.
- A transient 'subscript out of bounds' error comes from the `badge_`/`warn_`
  renderers when switching periods.
- Duty-hours visualization for coaches is not built.

Longer history lives in Claude memory (`project_coach_dash_*`). Update this
section when something ships.
