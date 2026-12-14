// @ts-check
/**
 * The UI of the crossfilter block: main's widget (crossfilter-widget.js), tied
 * to the block's host. The widget's data comes from the request `payload`,
 * which reads the config args of the state, so the client asks again when one
 * of them changes. The filters come from the state, and what the widget sent
 * to Shiny inputs on main is an edit of the state here.
 */
import { follow } from "@blockr/core/binding";
import { CrossfilterBlock } from "./crossfilter-widget.js";

export const api = 1;

/** @param {any} x */
const isObj = (x) => x !== null && typeof x === "object" && !Array.isArray(x);

/** A JSON text with object keys sorted and empty objects dropped. @param {any} x */
function canon(x) {
  /** @param {any} v @returns {any} */
  const norm = (v) => {
    if (Array.isArray(v)) return v.map(norm);
    if (!isObj(v)) return v;
    /** @type {Record<string, any>} */
    const out = {};
    for (const k of Object.keys(v).sort()) {
      // A level list of one may come back from R as a bare value.
      const n = v[k] !== null && typeof v[k] !== "object" ? [v[k]] : norm(v[k]);
      if (isObj(n) && Object.keys(n).length === 0) continue;
      out[k] = n;
    }
    return out;
  };
  return JSON.stringify(norm(x ?? {}));
}

/** @param {any} x */
const obj = (x) => (isObj(x) ? structuredClone(x) : {});

/** @type {import("@blockr/core").BlockModule<any>} */
export default {
  render({ el, host }) {
    const root = document.createElement("div");
    root.className = "js-crossfilter-container";
    el.replaceChildren(root);

    /** @type {any} */
    const cb = new CrossfilterBlock(root);

    /** @param {Record<string, any>} change */
    const submit = (change) => {
      void host.submit(change).catch(() => {});
    };

    // The filters as the widget holds them, in the state's shape.
    const widgetFilters = () => {
      const v = cb._ready ? cb.getValue() : null;
      return v ? { filters: v.cat_filters, range_filters: v.rng_filters } : null;
    };

    /** @param {string} name @param {any} value */
    cb.onEmit = (name, value) => {
      const st = host.state();
      switch (name) {
        case "filters": {
          if (!value) return;
          if (canon(value.cat_filters) === canon(st.filters) &&
              canon(value.rng_filters) === canon(st.range_filters)) return;
          submit({ filters: value.cat_filters, range_filters: value.rng_filters });
          return;
        }
        case "set_featured":
          submit({ featured: Array.isArray(value) ? value : [] });
          return;
        case "measure_switch":
          submit({ measure: value });
          return;
        case "agg_func_switch":
          submit({ agg_func: value });
          return;
        case "add_filter": {
          const active = obj(st.active_dims);
          const cur = Array.isArray(active[value.table]) ? active[value.table] : [];
          if (cur.includes(value.dim)) return;
          active[value.table] = [...cur, value.dim];
          submit({ active_dims: active });
          return;
        }
        case "remove_filter": {
          const active = obj(st.active_dims);
          const cur = Array.isArray(active[value.table]) ? active[value.table] : [];
          active[value.table] = cur.filter((/** @type {string} */ d) => d !== value.dim);
          if (!active[value.table].length) delete active[value.table];
          const filters = obj(st.filters);
          const ranges = obj(st.range_filters);
          for (const f of [filters, ranges]) {
            if (isObj(f[value.table])) {
              delete f[value.table][value.dim];
              if (!Object.keys(f[value.table]).length) delete f[value.table];
            }
          }
          submit({ active_dims: active, filters, range_filters: ranges });
          return;
        }
        case "set_subgroup":
          submit({ subgroup: value ? String(value) : undefined });
          return;
        case "set_group_none":
          submit({ group_none: !!value });
          return;
        case "set_pinned":
          submit({ pinned: value ? String(value) : undefined });
          return;
        case "swap_split":
          if (st.pinned && st.subgroup) submit({ pinned: st.subgroup, subgroup: st.pinned });
          return;
        case "set_groups": {
          const groups = obj(st.groups);
          const col = String(value.column);
          if (cb.groupDefs[col]) {
            /** @type {Record<string, any>} */
            const def = { columns: value.columns };
            if (Array.isArray(value.hidden_pools) && value.hidden_pools.length) {
              def.hidden_pools = value.hidden_pools;
            }
            groups[col] = def;
          } else {
            delete groups[col];
          }
          submit({ groups });
          return;
        }
      }
    };

    let loaded = false;
    // Not `groups`: the widget holds its edit, and a groups edit that re-asked
    // would rebuild the band under the user, as on main.
    const CONFIG = ["active_dims", "measure", "agg_func", "featured", "pinned",
      "subgroup", "group_none"];
    const payload = follow(host, "payload", {
      // The state args the request reads: the client asks again as they change.
      reads: () => CONFIG.map((k) => host.state()[k] ?? null),
      answer(answer) {
        const raw = Array.isArray(answer) ? answer[0] : answer;
        const msg = typeof raw === "string" ? JSON.parse(raw) : raw;
        if (!isObj(msg)) return;
        const st = host.state();
        msg.cat_filters = obj(st.filters);
        msg.rng_filters = obj(st.range_filters);
        loaded = true;
        void cb.setData(msg);
      },
    });

    // A change of the state that the widget did not make, such as undo or an
    // assistant: filters and groups are redrawn in place, the config args
    // reach the widget through the payload, which the client asks for again.
    const offState = host.on("state", () => {
      if (!loaded || !cb._ready) return;
      const st = host.state();
      const mine = widgetFilters();
      if (mine && (canon(mine.filters) !== canon(st.filters) ||
                   canon(mine.range_filters) !== canon(st.range_filters))) {
        cb.setExternalFilters(obj(st.filters), obj(st.range_filters));
      }
      if (canon(cb.groupDefs) !== canon(st.groups)) {
        cb.setExternalGroups(obj(st.groups));
      }
    });

    return () => {
      offState();
      payload.release();
      clearTimeout(cb._submitTimer);
      document.removeEventListener("click", cb._onDocClick);
      cb._teardown?.();
    };
  },
};
