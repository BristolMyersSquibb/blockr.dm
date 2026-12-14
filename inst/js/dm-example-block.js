// @ts-check
/** The UI of the dm example block: one table picker on the state arg `dataset`. */
import { tablePicker } from "./dm-table-picker.js";

export const api = 1;

/** @type {import("@blockr/core").BlockModule<{ dataset: string }>} */
export default {
  render({ el, host }) {
    const wrap = document.createElement("div");
    wrap.className = "dm-picker-wrap";
    el.replaceChildren(wrap);
    const picker = tablePicker(host, wrap, { arg: "dataset", request: "datasets", mode: "single", placeholder: "Select dataset\u2026" });
    return picker.release;
  },
};
