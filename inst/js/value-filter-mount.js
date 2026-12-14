// @ts-check
/**
 * Ties main's FilterBlock (value-filter-widget.js) to a block host: the
 * column list comes from the request `columns`, a column's values from the
 * request `values` as its dropdown opens, and an edit goes to the state arg
 * `state` through core's bind(), which also redraws the widget on a change
 * that it did not make, such as undo or a drill claim.
 */
import { bind, follow } from "@blockr/core/binding";
import { FilterBlock } from "./value-filter-widget.js";

/** R writes every vector as an array. @param {any} x */
const one = (x) => (Array.isArray(x) ? x[0] : x);

/** @param {any} answer */
function columnMeta(answer) {
  const cols = Array.isArray(answer?.columns) ? answer.columns : [];
  return {
    is_dm: one(answer?.is_dm) === true,
    columns: cols.map((/** @type {any} */ c) => {
      /** @type {Record<string, any>} */
      const out = {};
      for (const k of Object.keys(c)) out[k] = one(c[k]);
      return out;
    }),
  };
}

/** @param {any} answer */
function valueOptions(answer) {
  if (!Array.isArray(answer)) return [];
  return answer.map((o) => {
    if (o !== null && typeof o === "object" && !Array.isArray(o)) {
      /** @type {Record<string, any>} */
      const out = {};
      for (const k of Object.keys(o)) out[k] = one(o[k]);
      return out;
    }
    return String(one(o));
  });
}

/**
 * @param {import("@blockr/core").BlockHost<any>} host
 * @param {HTMLElement} el
 * @returns {{ root: HTMLElement, release: () => void }}
 */
export function mountFilter(host, el) {
  const root = document.createElement("div");
  root.className = "bi-filter-container";
  el.replaceChildren(root);

  /** @type {any} */
  const fb = new FilterBlock(root);

  /** @param {string} key @param {any} state */
  const ask = async (key, state) =>
    valueOptions(await host.request("values", { key, state }, { notifier: () => {} }));

  fb._askValues = (/** @type {string} */ key, /** @type {number} */ seq, /** @type {any} */ state) => {
    ask(key, state).then(
      (opts) => fb.receiveColumnValues(key, opts, seq),
      () => fb.receiveColumnValues(key, [], seq),
    );
  };
  fb.loadValues = ask;

  const binding = bind(host, "state", (value) => {
    fb.setState(value && typeof value === "object" ? value : { columns: [] });
  });
  fb.onSubmit = (/** @type {any} */ state) => {
    void binding.commit(state);
  };

  const columns = follow(host, "columns", {
    answer(answer) {
      fb.updateColumns(columnMeta(answer));
    },
  });

  return {
    root,
    release() {
      columns.release();
      binding.release();
      clearTimeout(fb._debounceTimer);
      document.removeEventListener("click", fb._onDocClick, true);
      for (const s of Object.values(fb._bodySelects || {})) s?.destroy?.();
      fb._fieldSelect?.destroy?.();
      fb._tableSelect?.destroy?.();
    },
  };
}
