/**
 * FilterBlock — minimal value filter for a data frame or a dm.
 *
 * Body (card body): one row per active entry, each with a Blockr.Select
 *   (single or multi depending on the entry's mode).
 * Gear popover:
 *   - df input: "Fields" multi-select picks columns; per-column mode pill.
 *   - dm input: "Table" single-select scopes the "Fields" multi-select to one
 *     table at a time. Active entries from other tables persist; the mode
 *     toggles row shows every active entry across all tables.
 *
 * State emitted (and received) matches the R-side column-object shape:
 *   { columns: [{ name, table?, mode, values }, ...] }
 *
 * Depends on: blockr-core.js, blockr-select.js (from blockr.dplyr).
 */
(() => {
  'use strict';

  const optValueOf = (o) => (typeof o === 'object' && o !== null ? o.value : o);

  // Qualified key uniquely identifies a column. For df input the column name
  // alone is unique. For dm input we need table+name because two tables can
  // share a column name (e.g. policy_id on both locations and claims).
  const qualKey = (name, table) =>
    (table != null && table !== '') ? (table + '.' + name) : name;

  class FilterBlock {
    constructor(el) {
      this.el = el;
      this.isDm = false;
      this.operator = '&';   // how column conditions combine (df input only)
      this.columns = [];     // [{value, label, type?, table?, column?}] all columns
      this.colLabels = {};   // qualKey -> label
      this.colTypes = {};    // qualKey -> coarse type ('logical' or '')
      this.colValues = {};   // qualKey -> options array (loaded lazily on open)
      // A column's list depends on the other columns' picks (R counts each
      // value's rows under them), so a list is loaded FOR a narrowing
      // signature (_narrowSig). An open whose signature differs from the one
      // the list was loaded for asks again; the stale list shows meanwhile.
      this._loadedSig = {};  // qualKey -> signature the values were loaded for
      this._pendingSig = {}; // qualKey -> signature of the request in flight
      this._requests = {};   // seq -> { key, sig }
      this._requestSeq = 0;
      this._emptyObservers = {}; // qualKey -> MutationObserver on its listbox
      this.tables = [];      // [string] only for dm — ordered table names
      this.currentTable = ''; // dm: which table the Fields picker is scoped to
      this.entries = [];     // [{name, table?, mode, values}] active filters

      this._callback = null;
      this._submitted = false;
      this._debounceTimer = null;
      this._popoverOpen = false;

      this._fieldSelect = null;
      this._tableSelect = null;
      this._modePills = {};
      this._bodySelects = {};
      this._selectWraps = {}; // qualKey -> element the body select sits in

      this._buildDOM();
      this._renderBody();
    }

    // A value pick is a final, discrete choice — submit it right away so the
    // preview updates without a debounce delay. Rapid edits (e.g. toggling
    // several multi-select values) still coalesce via a short debounce.
    _autoSubmit(delay = 200) {
      clearTimeout(this._debounceTimer);
      if (delay <= 0) {
        this._submit();
      } else {
        this._debounceTimer = setTimeout(() => this._submit(), delay);
      }
    }

    _buildDOM() {
      this.card = document.createElement('div');
      this.card.className = 'bi-filter-card';
      this.card.style.position = 'relative';
      this.el.appendChild(this.card);

      // Gear header (top-right) — same markup as blockr.dplyr blocks.
      const gearHeader = document.createElement('div');
      gearHeader.className = 'blockr-gear-header';
      this.gearBtn = document.createElement('button');
      this.gearBtn.type = 'button';
      this.gearBtn.className = 'blockr-gear-btn';
      this.gearBtn.innerHTML = Blockr.icons.gear;
      this.gearBtn.title = 'Advanced settings';
      this.gearBtn.addEventListener('click', (e) => {
        e.stopPropagation();
        this._togglePopover();
      });
      gearHeader.appendChild(this.gearBtn);
      this.card.appendChild(gearHeader);

      this._buildPopover();

      this.bodyEl = document.createElement('div');
      this.bodyEl.className = 'bi-filter-body';
      this.card.appendChild(this.bodyEl);

      // CAPTURE phase: Blockr.Select handles the option click in the bubble
      // phase and re-renders the dropdown, detaching the clicked <option> from
      // the DOM. By the time a bubble-phase document handler ran, e.target would
      // be detached and e.target.closest() would return null — so the guard
      // below has to test the target while it is still attached, i.e. on the way
      // DOWN. Blockr.Select portals its open dropdown to document.body, so an
      // option click is outside the band's DOM; without this guard, picking a
      // field would close the whole band (and its dropdown) on every pick.
      document.addEventListener('click', (e) => {
        const inSelectMenu = e.target.closest &&
          e.target.closest('.blockr-select__dropdown');
        if (this._popoverOpen && this.popoverEl &&
            !this.popoverEl.contains(e.target) &&
            !this.gearBtn.contains(e.target) &&
            !inSelectMenu) {
          this._closePopover();
        }
      }, true);
    }

    _buildPopover() {
      this.popoverEl = document.createElement('div');
      // In-flow settings band (not the floating .blockr-popover): it sits
      // between the gear header and the body, so opening it pushes the block
      // content down and it can never overflow a narrow sidebar. Rows keep the
      // .blockr-popover-* classes (child-keyed styles, position-neutral).
      this.popoverEl.className = 'bi-filter-settings';
      this.popoverEl.style.display = 'none';

      // Table row (dm only — hidden in df mode).
      this.tableRow = document.createElement('div');
      this.tableRow.className = 'blockr-popover-row bi-filter-table-row';
      this.tableRow.style.display = 'none';

      const tableLabel = document.createElement('label');
      tableLabel.className = 'blockr-popover-label';
      tableLabel.textContent = 'Table';
      this.tableRow.appendChild(tableLabel);

      this.tableSelectWrap = document.createElement('div');
      this.tableSelectWrap.className = 'blockr-popover-select-wrap';
      this.tableRow.appendChild(this.tableSelectWrap);

      this.popoverEl.appendChild(this.tableRow);

      // Fields multi-select.
      const fieldsRow = document.createElement('div');
      fieldsRow.className = 'blockr-popover-row';
      const fieldsLabel = document.createElement('label');
      fieldsLabel.className = 'blockr-popover-label';
      fieldsLabel.textContent = 'Fields';
      fieldsRow.appendChild(fieldsLabel);

      this.fieldsWrap = document.createElement('div');
      this.fieldsWrap.className = 'blockr-popover-select-wrap';
      fieldsRow.appendChild(this.fieldsWrap);

      this.popoverEl.appendChild(fieldsRow);

      // Per-entry mode toggles (one per active entry across all tables).
      this.modesContainer = document.createElement('div');
      this.modesContainer.className = 'bi-filter-modes';
      this.popoverEl.appendChild(this.modesContainer);

      // Combine row: AND/OR value pill (same as blockr.dplyr's filter block).
      // A builder-level option, so it lives in the gear, not the body. Only
      // meaningful with two or more conditions, and only on df input: dm
      // filtering cascades per table via chained dm_filter(), which is
      // inherently AND, so offering OR there would lie about the semantics.
      this.opRow = document.createElement('div');
      this.opRow.className = 'blockr-popover-row bi-filter-op-row';
      this.opRow.style.display = 'none';
      const opLabel = document.createElement('label');
      opLabel.className = 'blockr-popover-label';
      opLabel.textContent = 'Combine';
      this.opRow.appendChild(opLabel);
      this.opPill = document.createElement('button');
      this.opPill.type = 'button';
      this.opPill.className = 'blockr-pill bi-filter-op-toggle';
      this.opPill.textContent = 'AND';
      // The pill shows the operator; its tooltip and screen readers say what
      // a click does.
      const opTip =
        'Toggle between AND (all conditions must match) and OR (any condition can match)';
      this.opPill.setAttribute('aria-description', opTip);
      Blockr.tooltip.set(this.opPill, opTip);
      this.opPill.addEventListener('click', () => {
        this.operator = this.operator === '&' ? '|' : '&';
        this.opPill.textContent = this.operator === '&' ? 'AND' : 'OR';
        this._autoSubmit(0);
      });
      this.opRow.appendChild(this.opPill);
      this.popoverEl.appendChild(this.opRow);

      this.card.appendChild(this.popoverEl);
    }

    // Sync the gear's Combine row with the current operator/entries: shown
    // for df input with 2+ conditions, hidden otherwise (and always for dm).
    _refreshOpRow() {
      this.opPill.textContent = this.operator === '&' ? 'AND' : 'OR';
      this.opRow.style.display =
        (!this.isDm && this.entries.length >= 2) ? '' : 'none';
    }

    _columnsForCurrentTable() {
      if (!this.isDm) return this.columns;
      const tbl = this.currentTable;
      if (!tbl) return [];
      return this.columns.filter((c) => c.table === tbl);
    }

    _selectedColumnNamesForCurrentTable() {
      if (!this.isDm) {
        return this.entries.map((e) => e.name);
      }
      const tbl = this.currentTable;
      return this.entries.filter((e) => e.table === tbl).map((e) => e.name);
    }

    _rebuildFieldsSelect() {
      // Re-create the Fields multi-select with options scoped to the current
      // table (dm mode) or all columns (df mode).
      this.fieldsWrap.innerHTML = '';
      const cols = this._columnsForCurrentTable();
      // For dm mode, the option's `value` is the bare column name (entries
      // in this picker are within the current table); label is the column
      // name plus its label if any.
      const opts = this.isDm
        ? cols.map((c) => ({ value: c.column, label: c.label || '' }))
        : cols;
      const selected = this._selectedColumnNamesForCurrentTable();
      this._fieldSelect = Blockr.Select.multi(this.fieldsWrap, {
        options: opts,
        selected: selected.slice(),
        placeholder: 'Select columns…',
        reorderable: false,
        onChange: (newNames) => {
          this._onFieldsChanged(newNames);
          this._autoSubmit();
        }
      });
    }

    _rebuildTableSelect() {
      if (!this.isDm) {
        this.tableRow.style.display = 'none';
        return;
      }
      this.tableRow.style.display = '';
      this.tableSelectWrap.innerHTML = '';
      const tblOpts = this.tables.map((t) => ({ value: t, label: t }));
      const cur = this.currentTable && this.tables.indexOf(this.currentTable) >= 0
        ? this.currentTable
        : (this.tables[0] || '');
      this.currentTable = cur;
      this._tableSelect = Blockr.Select.single(this.tableSelectWrap, {
        options: tblOpts,
        selected: cur,
        placeholder: 'Select table…',
        onChange: (t) => {
          this.currentTable = t || '';
          this._rebuildFieldsSelect();
        }
      });
    }

    _onFieldsChanged(newNamesInCurrentTable) {
      const newSet = new Set(newNamesInCurrentTable);
      const tbl = this.isDm ? this.currentTable : null;

      // Drop entries that belong to the current table but are no longer
      // selected. Keep entries from other tables intact.
      this.entries = this.entries.filter((e) => {
        const sameTable = this.isDm ? (e.table === tbl) : true;
        if (!sameTable) return true;
        return newSet.has(e.name);
      });

      // Add new entries for newly-selected names that weren't present yet.
      newNamesInCurrentTable.forEach((nm) => {
        const exists = this.entries.some((e) =>
          (this.isDm ? (e.table === tbl) : true) && e.name === nm);
        if (exists) return;
        const entry = { name: nm, mode: 'single', values: [] };
        if (this.isDm) entry.table = tbl;
        if (this.colTypes[qualKey(nm, this.isDm ? tbl : undefined)] === 'logical') {
          // A fresh flag checkbox starts checked: adding it means "require
          // this flag" (unchecked = no constraint, which would be a no-op).
          entry.values = ['TRUE'];
        } else {
          const first = this._firstValueOf(entry);
          if (first != null) entry.values = [String(first)];
        }
        this.entries.push(entry);
      });

      this._rebuildModes();
      this._renderBody();
    }

    _rebuildModes() {
      this._refreshOpRow();
      this.modesContainer.innerHTML = '';
      this._modePills = {};

      this.entries.forEach((entry, idx) => {
        const row = document.createElement('div');
        row.className = 'blockr-popover-row bi-filter-mode-row';

        const label = document.createElement('label');
        label.className = 'blockr-popover-label';
        const display = this.isDm
          ? entry.table + '.' + entry.name
          : entry.name;
        label.textContent = this.colLabels[qualKey(entry.name, entry.table)] || display;
        row.appendChild(label);

        const pill = document.createElement('button');
        pill.type = 'button';
        pill.className = 'blockr-pill blockr-popover-toggle';
        this._stylePill(pill, entry.mode || 'single');
        const modeTip = 'Toggle between single- and multi-select';
        pill.setAttribute('aria-description', modeTip);
        Blockr.tooltip.set(pill, modeTip);
        pill.addEventListener('click', () => {
          const cur = this.entries[idx];
          const newMode = (cur.mode === 'multi') ? 'single' : 'multi';
          cur.mode = newMode;
          this._stylePill(pill, newMode);
          if (newMode === 'single' &&
              (!Array.isArray(cur.values) || cur.values.length !== 1)) {
            const first = this._firstValueOf(cur);
            cur.values = first != null ? [String(first)] : [];
          }
          this._renderBody();
          this._autoSubmit();
        });

        row.appendChild(pill);
        this._modePills[qualKey(entry.name, entry.table)] = pill;
        this.modesContainer.appendChild(row);
      });
    }

    _stylePill(pill, mode) {
      pill.textContent = mode === 'multi' ? 'Multi' : 'Single';
      pill.classList.toggle('blockr-popover-toggle-active', mode === 'multi');
    }

    // The first value in the column's natural order (R sends the options in
    // that order; zero-row values only sink on display), so a single-select
    // default does not depend on the other columns' picks.
    _firstValueOf(entry) {
      const opts = this.colValues[qualKey(entry.name, entry.table)] || [];
      if (opts.length === 0) return null;
      return optValueOf(opts[0]);
    }

    // What a column's list is narrowed by: the other active columns' picks,
    // on a dm only those of the same table. With OR on a data frame nothing
    // narrows. Mirrors narrowing_condition() in R.
    _narrowSig(key) {
      if (!this.isDm && this.operator === '|') return '|';
      const own = this.entries.find((e) => qualKey(e.name, e.table) === key);
      const tbl = own ? own.table : (this.columns.find((c) =>
        (this.isDm ? qualKey(c.column, c.table) : c.value) === key) || {}).table;
      const others = this.entries
        .filter((e) => qualKey(e.name, e.table) !== key)
        .filter((e) => !this.isDm || e.table === tbl)
        .map((e) => [e.table || '', e.name, e.mode || 'single',
                     (Array.isArray(e.values) ? e.values : []).map(String)]);
      return JSON.stringify(others);
    }

    // Lazy value loading: ask R for one column's values on dropdown-open.
    // No-op while the list in hand (or the request in flight) was loaded for
    // the current picks of the other columns.
    _requestColumnValues(key) {
      const sig = this._narrowSig(key);
      if (this._loadedSig[key] === sig) return;
      if (this._pendingSig[key] === sig) return;
      this._pendingSig[key] = sig;
      const seq = ++this._requestSeq;
      this._requests[seq] = { key, sig };
      // The state goes along: a pick in another column is submitted after a
      // debounce, so the server's copy can still be the one before it.
      Shiny.setInputValue(
        this.el.id + '_request_values',
        { key: key, seq: seq, state: this._compose() },
        { priority: 'event' }
      );
    }

    // Live values in their natural order, then the values the other picks
    // leave no rows for (count 0), as the crossfilter's lists do.
    _displayOptions(key) {
      const opts = this.colValues[key] || [];
      const isEmpty = (o) => typeof o === 'object' && o !== null && o.count === 0;
      return opts.filter((o) => !isEmpty(o)).concat(opts.filter(isEmpty));
    }

    // A column's row counts under the other picks, by value.
    _counts(key) {
      const out = new Map();
      (this.colValues[key] || []).forEach((o) => {
        if (typeof o === 'object' && o !== null && typeof o.count === 'number') {
          out.set(String(o.value), o.count);
        }
      });
      return out;
    }

    // Show each value's row count in an open list, and grey the values at
    // 0. Blockr.Select has no option field for either, so the rows are
    // marked by their data-value: the count goes in data-bi-count, which the
    // CSS prints. The listbox element lives for the select's life and only
    // its rows are rebuilt on a render, so one observer per select re-marks
    // them after every render.
    _markEmptyRows(key, sel) {
      const wrap = sel && this._selectWraps[key];
      const ctl = wrap && wrap.querySelector('[aria-controls]');
      const listbox = ctl && document.getElementById(ctl.getAttribute('aria-controls'));
      if (!listbox) return;
      const mark = () => {
        const counts = this._counts(key);
        listbox.querySelectorAll('.blockr-select__option[data-value]').forEach((row) => {
          const n = counts.get(row.getAttribute('data-value'));
          if (n == null) {
            row.removeAttribute('data-bi-count');
          } else {
            row.setAttribute('data-bi-count', n.toLocaleString());
          }
          row.classList.toggle('bi-filter-opt-empty', n === 0);
        });
      };
      if (!this._emptyObservers[key] || this._emptyObservers[key].target !== listbox) {
        if (this._emptyObservers[key]) this._emptyObservers[key].obs.disconnect();
        const obs = new MutationObserver(mark);
        obs.observe(listbox, { childList: true });
        this._emptyObservers[key] = { obs, target: listbox };
      }
      mark();
    }

    _onSelectOpen(key) {
      this._requestColumnValues(key);
      this._markEmptyRows(key, this._bodySelects[key]);
    }

    // R -> JS: a column's value options arrived. Store them and swap the
    // option list into the matching body select IN PLACE (a re-render would
    // destroy the just-opened dropdown), clearing its loading state.
    receiveColumnValues(key, opts, seq) {
      const req = seq != null ? this._requests[seq] : null;
      if (seq != null) delete this._requests[seq];
      // An answer for an older request than the one in flight: drop it.
      if (req && this._pendingSig[key] != null && this._pendingSig[key] !== req.sig) return;
      delete this._pendingSig[key];
      this.colValues[key] = opts || [];
      this._loadedSig[key] = req ? req.sig : this._narrowSig(key);
      const sel = this._bodySelects[key];
      if (sel) {
        if (sel.updateOptions) sel.updateOptions(this._displayOptions(key));
        if (sel.setLoading) sel.setLoading(false);
        this._markEmptyRows(key, sel);
      }
    }

    _renderBody() {
      Object.values(this._bodySelects).forEach((s) => s && s.destroy && s.destroy());
      this._bodySelects = {};
      this._selectWraps = {};
      Object.values(this._emptyObservers).forEach((o) => o.obs.disconnect());
      this._emptyObservers = {};
      this.bodyEl.innerHTML = '';

      if (this.entries.length === 0) {
        const empty = document.createElement('div');
        empty.className = 'bi-filter-empty';
        empty.textContent = 'No filters. Click the gear to add fields.';
        this.bodyEl.appendChild(empty);
        return;
      }

      this.entries.forEach((entry, idx) => {
        const entryKey = qualKey(entry.name, entry.table);
        const entryMode = entry.mode || 'single';

        // Boolean column in single mode: one compact checkbox row — the box
        // itself, then the column name + sublabel as the checkbox label. No
        // label-above and no bordered row wrap (deliberately quieter than
        // the selects; a stack of flags should scan like an option list).
        // Include semantics: checked = require the flag (`col %in% TRUE`),
        // unchecked = NO constraint from this column (empty values). FALSE
        // or NA targeting = flip the column to Multi in the gear, or use
        // the dplyr filter.
        // The checkbox is the design system's boolean control,
        // Blockr.checkbox() from blockr.ui. The sublabel goes inside its
        // label, so a click on either toggles it.
        if (entryMode === 'single' && this.colTypes[entryKey] === 'logical') {
          const item = document.createElement('div');
          item.className = 'bi-filter-item bi-filter-item-bool';
          const cb = Blockr.checkbox(
            this.isDm ? entry.table + '.' + entry.name : entry.name,
            String((entry.values || [])[0]) === 'TRUE',
            (checked) => {
              this.entries[idx].values = checked ? ['TRUE'] : [];
              this._autoSubmit(0);
            }
          );
          cb.el.classList.add('bi-filter-bool-checkbox');
          const subText = this.colLabels[entryKey];
          if (subText) {
            const subEl = document.createElement('span');
            subEl.className = 'bi-filter-label-sublabel';
            subEl.textContent = subText;
            cb.el.appendChild(subEl);
          }
          item.appendChild(cb.el);
          this.bodyEl.appendChild(item);
          return;
        }

        // Stacked layout: label above, full-width select below (classic form
        // field). Value filters often sit in a narrow sidebar, so the 50/50
        // label|select split used by mutate/summarize doesn't fit here.
        const item = document.createElement('div');
        item.className = 'bi-filter-item';

        const label = document.createElement('label');
        label.className = 'blockr-label bi-filter-label';
        const display = this.isDm
          ? entry.table + '.' + entry.name
          : entry.name;
        label.appendChild(document.createTextNode(display));
        const sub = this.colLabels[qualKey(entry.name, entry.table)];
        if (sub) {
          const subEl = document.createElement('span');
          subEl.className = 'bi-filter-label-sublabel';
          subEl.textContent = sub;
          label.appendChild(subEl);
        }
        item.appendChild(label);

        const row = document.createElement('div');
        row.className = 'blockr-row bi-filter-row';
        item.appendChild(row);

        const wrap = document.createElement('div');
        wrap.className = 'bi-filter-select-wrap';
        row.appendChild(wrap);

        const mode = entry.mode || 'single';
        const key = qualKey(entry.name, entry.table);
        const opts = this._displayOptions(key);
        const sel = Array.isArray(entry.values) ? entry.values : [];

        // Values load lazily on first dropdown-open. Saved selections still
        // render (single-select falls back to the value text; multi-select
        // renders chips from `selected`) so chips show before the list lands.
        // A list loaded for other picks shows until the fresh one lands.
        const loading = !(key in this.colValues);
        if (mode === 'single') {
          this._bodySelects[key] = Blockr.Select.single(wrap, {
            options: opts,
            selected: sel[0] != null ? sel[0] : null,
            placeholder: 'Select value…',
            loading: loading,
            onOpen: () => this._onSelectOpen(key),
            onChange: (v) => {
              const cur = this.entries[idx];
              if (v == null || v === '') {
                const first = this._firstValueOf(cur);
                cur.values = first != null ? [String(first)] : [];
              } else {
                cur.values = [String(v)];
              }
              // Single-select picks are final — submit immediately, no debounce.
              this._autoSubmit(0);
            }
          });
        } else {
          this._bodySelects[key] = Blockr.Select.multi(wrap, {
            options: opts,
            selected: sel.slice(),
            // Nothing picked adds no condition: every value passes. Say so,
            // rather than "Select values…", which reads as none selected.
            placeholder: 'All',
            reorderable: false,
            loading: loading,
            onOpen: () => this._onSelectOpen(key),
            // The entry itself, not its index: a select destroyed open by a
            // redraw reports late, when the entries may already be new.
            onChange: (vals) => {
              entry.values = vals.map(String);
              this._autoSubmit();
            }
          });
        }

        this._selectWraps[key] = wrap;
        this.bodyEl.appendChild(item);
      });
    }

    _togglePopover() {
      this._popoverOpen ? this._closePopover() : this._openPopover();
    }

    _openPopover() {
      this.popoverEl.style.display = 'block';
      this._popoverOpen = true;
      this.gearBtn.classList.add('blockr-gear-active');
    }

    _closePopover() {
      this.popoverEl.style.display = 'none';
      this._popoverOpen = false;
      this.gearBtn.classList.remove('blockr-gear-active');
    }

    _compose() {
      // Emit the column-object state shape. Each entry carries name + table?
      // + mode + values.
      const cols = this.entries.map((e) => {
        const out = { name: e.name, mode: e.mode || 'single',
                      values: (Array.isArray(e.values) ? e.values : []).slice() };
        if (this.isDm && e.table != null && e.table !== '') out.table = e.table;
        return out;
      });
      return { columns: cols, operator: this.operator };
    }

    _submit() {
      this._submitted = true;
      if (this._callback) this._callback(true);
    }

    getValue() {
      if (!this._submitted) return null;
      return this._compose();
    }

    setState(state) {
      const colsIn = (state && state.columns) || [];
      // Accept the column-object list shape only — R-side auto-migration
      // ensures we never see the old parallel-list shape.
      this.entries = [];
      colsIn.forEach((e) => {
        const vals = (e && e.values != null)
          ? (Array.isArray(e.values) ? e.values.map(String) : [String(e.values)])
          : [];
        const entry = {
          name:   (e && e.name) || '',
          mode:   (e && e.mode) || 'single',
          values: vals
        };
        if (e && e.table != null && e.table !== '') entry.table = e.table;
        this.entries.push(entry);
      });
      this.operator = (state && state.operator === '|') ? '|' : '&';
      this._rebuildTableSelect();
      this._rebuildFieldsSelect();
      this._rebuildModes();
      this._renderBody();
    }

    updateColumns(payload) {
      this.columns = (payload && payload.columns) || [];
      this.isDm = !!(payload && payload.is_dm);

      // A data change invalidates any cached values — they reload lazily on
      // the next dropdown-open. The startup payload carries column metadata
      // only (no value lists); that is what keeps startup cheap on a dm.
      this.colValues = {};
      this._loadedSig = {};
      this._pendingSig = {};
      this._requests = {};

      this.colLabels = {};
      this.colTypes = {};
      const tableSet = new Set();
      this.columns.forEach((c) => {
        const key = this.isDm
          ? qualKey(c.column, c.table)
          : (c.value || c);
        const lab = (typeof c === 'object' && c !== null && c.label) ? c.label : '';
        this.colLabels[key] = lab;
        this.colTypes[key] =
          (typeof c === 'object' && c !== null && c.type) ? c.type : '';
        if (this.isDm && c.table) tableSet.add(c.table);
      });
      this.tables = Array.from(tableSet);

      // Drop entries whose column or table is no longer present.
      const validKeys = new Set();
      this.columns.forEach((c) => {
        const key = this.isDm ? qualKey(c.column, c.table) : c.value;
        validKeys.add(key);
      });
      this.entries = this.entries.filter((e) =>
        validKeys.has(qualKey(e.name, e.table)));

      // Saved entry values are kept as-is: their column options are not yet
      // loaded, so there is nothing to prune against here. The R side's
      // `enforce_single_rule` fills empty single-selects and drops
      // schema-missing entries, pushing the corrected state back via
      // `bi-filter-update`.

      // For dm mode, pick a default current table if not already set.
      if (this.isDm) {
        if (!this.currentTable || this.tables.indexOf(this.currentTable) < 0) {
          this.currentTable = this.tables[0] || '';
        }
      } else {
        this.currentTable = '';
      }

      this._rebuildTableSelect();
      this._rebuildFieldsSelect();
      this._rebuildModes();
      this._renderBody();
    }
  }

  // --- Shiny input binding ---

  const binding = new Shiny.InputBinding();

  Object.assign(binding, {
    find: (scope) => $(scope).find('.bi-filter-container'),
    getId: (el) => el.id || null,
    getValue: (el) => (el._block ? el._block.getValue() : null),
    setValue: (el, value) => { if (el._block) el._block.setState(value); },
    subscribe: (el, callback) => {
      if (el._block) el._block._callback = () => callback(true);
    },
    unsubscribe: (el) => {
      if (el._block) el._block._callback = null;
    },
    initialize: (el) => {
      el._block = new FilterBlock(el);
      // Replays in dependency order: columns first, then the state that
      // references them. `pendingById` holds pushes that arrived before the
      // element existed at all (lazy dockview panel); the `el._pending*`
      // slots hold pushes that found the element but not yet the binding.
      const queued = pendingById[el.id];
      delete pendingById[el.id];
      const columns = (queued && queued.columns) || el._pendingColumns;
      if (columns) {
        el._block.updateColumns(columns);
        delete el._pendingColumns;
      }
      const state = (queued && queued.state) || el._pendingState;
      if (state) {
        el._block.setState(state);
        delete el._pendingState;
      }
      // Announce the (re)bind to the server. In a deferred dock panel this
      // script loads with the panel on first visit, so pushes flushed at
      // boot were dropped before ANY handler existed -- nothing client-side
      // can replay those. The server answers by re-sending columns + state.
      Shiny.setInputValue(el.id + '_ready', Date.now(), { priority: 'event' });
    },
    receiveMessage: (el, data) => {
      if (data && data.state && el._block) el._block.setState(data.state);
    }
  });

  Shiny.inputBindings.register(binding, 'blockr.bi.filter');

  // Pushes that arrived before their container was in the DOM (a lazy
  // dockview panel mounts long after the block server flushed them).
  // Latest wins per id, replayed from the binding's initialize(); no
  // expiry -- the old 5 s retry window lost any panel visited later.
  const pendingById = {};

  const enqueue = (id, kind, payload) => {
    if (!pendingById[id]) pendingById[id] = {};
    pendingById[id][kind] = payload;
  };

  const pumpColumns = (id, payload) => {
    const el = document.getElementById(id);
    if (el && el._block) {
      el._block.updateColumns(payload);
    } else if (el) {
      el._pendingColumns = payload;
    } else {
      enqueue(id, 'columns', payload);
    }
  };

  Shiny.addCustomMessageHandler('bi-filter-columns', (msg) => {
    pumpColumns(msg.id, {
      columns: msg.columns,
      values: msg.values,
      is_dm: msg.is_dm
    });
  });

  Shiny.addCustomMessageHandler('bi-filter-column-values', (msg) => {
    const el = document.getElementById(msg.id);
    if (el && el._block) {
      el._block.receiveColumnValues(msg.key, msg.values, msg.seq);
    }
  });

  Shiny.addCustomMessageHandler('bi-filter-update', (msg) => {
    const el = document.getElementById(msg.id);
    if (el && el._block) {
      el._block.setState(msg.state);
    } else if (el) {
      el._pendingState = msg.state;
    } else {
      enqueue(msg.id, 'state', msg.state);
    }
  });
})();
