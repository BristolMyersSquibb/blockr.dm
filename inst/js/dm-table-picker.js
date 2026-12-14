// @ts-check
/**
 * A table picker of the dm blocks: main's Blockr.Select (legacy-ui.js), single
 * or multi, tied to one state arg by core's bind(). Its options come from a
 * request of the block that lists the tables of the input, each as
 * { name, label }. It replaces main's dm-table-picker.js, whose options and
 * selection R pushed as a Shiny custom message.
 */
import { bind, follow } from "@blockr/core/binding";
import Blockr from "./legacy-ui.js";

/**
 * @param {import("@blockr/core").BlockHost<any>} host
 * @param {HTMLElement} el
 * @param {{ arg: string, request: string, mode: "single" | "multi", placeholder?: string,
 *   exclude?: () => string[] }} opts
 *   `exclude` names tables the picker leaves out, read on each refresh().
 * @returns {{ release: () => void, refresh: () => void }}
 */
export function tablePicker(host, el, { arg, request, mode, placeholder, exclude }) {
  const multi = mode === "multi";
  /** @type {Array<{ value: string, label: string }>} */
  let all = [];
  /** @type {Array<{ value: string, label: string }>} */
  let options = [];
  const filtered = () => {
    const out = new Set(exclude ? exclude() : []);
    return all.filter((o) => !out.has(o.value));
  };
  /** @type {string[] | string} */
  let shown = multi ? [] : "";

  const factory = multi ? Blockr.Select.multi : Blockr.Select.single;
  const select = factory(el, {
    bordered: true,
    options,
    selected: shown,
    placeholder: placeholder ?? (multi ? "Select tables…" : "Select table…"),
    onChange: (/** @type {string[] | string} */ picked) => {
      shown = Array.isArray(picked) ? picked.slice() : picked;
      if (multi ? shown.length === 0 : !shown) {
        void binding.unset();
      } else {
        void binding.commit(shown);
      }
    },
  });
  select.el?.classList.add("blockr-select--bordered");

  const binding = bind(host, arg, (value) => {
    if (multi) {
      shown = Array.isArray(value) ? value.map(String) : [];
    } else {
      shown = typeof value === "string" ? value : Array.isArray(value) ? String(value[0] ?? "") : "";
    }
    select.setOptions(options, shown);
  });

  const offer = follow(host, request, {
    answer(answer) {
      all = Array.isArray(answer)
        ? answer.map((/** @type {any} */ t) => ({
            value: String(Array.isArray(t.name) ? t.name[0] : t.name),
            label: String((Array.isArray(t.label) ? t.label[0] : t.label) ?? ""),
          }))
        : [];
      options = filtered();
      select.setOptions(options, shown);
    },
  });

  return {
    refresh() {
      options = filtered();
      select.setOptions(options, shown);
    },
    release() {
      offer.release();
      binding.release();
      select.destroy?.();
    },
  };
}
