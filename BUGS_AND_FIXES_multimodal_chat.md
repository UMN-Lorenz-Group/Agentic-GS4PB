# Multimodal Chat — Bugs & Fixes Log

Feature branch: `feature/multimodal-chat`  
Worktree: `.claude/worktrees/multimodal-chat`  
Date: 2026-06-03

---

## Bug 1 — Python virtualenv missing in worktree

### Symptom
```
Error in reticulate::use_virtualenv("./renv/python/virtualenvs/renv-python-3.12", required = TRUE):
  Directory ... is not a Python virtualenv
```

### Root Cause
Git worktrees share the git history but have their own working directory.
The `App/renv/python/virtualenvs/` folder is not tracked by git (it is in
`.gitignore`) so it was absent in the new worktree.

### Fix
Created a Windows directory junction pointing the worktree's virtualenvs
folder to the main App's existing virtualenv:
```powershell
New-Item -ItemType Junction \
  -Path  ".claude/worktrees/multimodal-chat/App/renv/python/virtualenvs" \
  -Target "App/renv/python/virtualenvs"
```
No disk duplication — the junction is a zero-cost pointer.

---

## Bug 2 — API key error crashes app despite tryCatch

### Symptom
```
Warning: Error in anthropic_key: Can't find env var `ANTHROPIC_API_KEY`.
  at chat_perform / chat_async [chat_module.R#742]
```
The app crashed instead of failing gracefully.

### Root Cause
`ellmer::chat_anthropic()` is **lazy** — it creates the client object
without reading `ANTHROPIC_API_KEY`. The key is only looked up on the
**first `chat_async()` call**. The existing `tryCatch` only wrapped
`chat_anthropic()`, so it never caught the error; by the time the key
was needed, execution was inside `chat_async()` with no handler.

### Fix (`initSharedChat` in `chat_module.R`)
Added an **eager key check** inside the `tryCatch`, before `chat_anthropic()`:
```r
initSharedChat <- function(ps) {
  ps$chat_client <- tryCatch({
    if (!nzchar(Sys.getenv("ANTHROPIC_API_KEY")))
      stop("ANTHROPIC_API_KEY environment variable is not set.")
    ellmer::chat_anthropic(system_prompt = gs4pb_system_prompt(),
                           model = "claude-sonnet-4-6")
  }, error = function(e) {
    message("AI Assistant unavailable: ", conditionMessage(e))
    NULL
  })
  ...
}
```
If the key is absent, `ps$chat_client` is set to `NULL`. Every
`send_message()` already guards with `if (is.null(ps$chat_client)) return()`.

---

## Bug 3 — Image upload button not visible (first attempt)

### Symptom
The "📷 Attach image" / "📷 Image" button did not appear in either the
full-page AI Assistant tab or the floating chat widget.

### Root Cause (first diagnosis — incorrect)
Suspected `placeholder = NULL` collapsing Bootstrap's `input-group` and
the generic `.gs4pb-img-upload .btn` selector fighting with shinydashboard
button rules.

### Fix Applied (partial — did not fully resolve)
- Changed `.btn` selector → `.btn-file` (specific to Shiny's file button)
- Changed `placeholder = NULL` → `placeholder = "No file selected"`

---

## Bug 4 — Image upload button still not visible (root cause)

### Symptom
Button still absent after Bug 3 fix. DOM inspection via browser JavaScript
confirmed: `label_btn: display: "none"`.

### Root Cause (confirmed via JS DOM inspection)
Shiny renders the file button **inside a `<label>` element**:
```html
<label class="input-group-btn input-group-prepend">
  <span class="btn btn-default btn-file">
    📷 Image <input type="file" ...>
  </span>
</label>
```
Our CSS rule `.gs4pb-img-upload label { display: none !important; }` was
written to suppress Shiny's text label, but it also matched and hid this
**`<label>` wrapper around the button**, making the button invisible.

Additionally, hiding `.form-control[readonly]` with `display: none` caused
Bootstrap 3's `display: table` `input-group` to compute `width: 0px`
(the table had no columns left), collapsing the entire group.

### Fix (`app.R` custom CSS block)
1. **Changed `label` → `.control-label`** — only hides Shiny's text label
   (rendered as `<label class="control-label">`), not the button wrapper.
2. **Changed `display: none` → `width:0; padding:0; border:none`** on
   `.form-control[readonly]` — keeps the element in the DOM so Bootstrap 3's
   `display:table` input-group retains its column structure.

```css
.gs4pb-img-upload .control-label { display: none !important; }
.gs4pb-img-upload .form-control[readonly] {
  width: 0 !important;
  padding: 0 !important;
  border: none !important;
  min-width: 0 !important;
  overflow: hidden !important;
}
```

---

## Bug 5 — R parse error: "Possible missing comma"

### Symptom
```
Possible missing comma at:
140:  /* file button inside <label class="input-group-btn">, ...
```
App failed to load.

### Root Cause
CSS comments inside R's `HTML("...")` string contained `"` (double-quote)
characters (e.g. `class="input-group-btn"`). These terminated the R string
literal early, producing a parse error.

### Fix
Removed all `"` characters from CSS comments inside the `HTML()` call —
replaced `<label class="input-group-btn">` with `label.input-group-btn`
in plain text.

---

## Final Working State

| Component | Status |
|---|---|
| Python virtualenv in worktree | ✅ Junction to main App venv |
| Missing API key handling | ✅ Fails gracefully, chat disabled |
| Image upload button (floating widget) | ✅ Visible and functional |
| Image upload button (full-page AI tab) | ✅ Visible and functional |
| Image staging + preview thumbnail | ✅ Shows thumbnail + filename + clear button |
| Multimodal Claude API call (httr2) | ✅ Image + text sent to claude-sonnet-4-6 |
| Image embedded in chat bubble | ✅ Base64 data-URI inline in user bubble |
| Text-only fallback (ellmer) | ✅ Unchanged when no image staged |

---

## Commits on `feature/multimodal-chat`

| Hash | Message |
|---|---|
| `f164f8d` | Add multimodal image upload to AI chat (full-page + floating widget) |
| `79bedd2` | Fix: check ANTHROPIC_API_KEY eagerly in initSharedChat |
| `5934218` | Fix: image upload button not visible in chat UI |
| `a23762b` | Fix: image upload button still invisible — label CSS was hiding input-group-btn |
| `2ba5ef0` | Fix: remove double-quotes from CSS comment inside HTML() string |
