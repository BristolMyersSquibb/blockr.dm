// @ts-check
/** The UI of the dm pull block: one table picker on the state arg `table`. */
import { tablePicker } from "./dm-table-picker.js";

export const api = 1;

/** @type {import("@blockr/core").BlockModule<{ table: string }>} */
export default {
  render({ el, host }) {
    const wrap = document.createElement("div");
    wrap.className = "dm-picker-wrap";
    el.replaceChildren(wrap);
    const picker = tablePicker(host, wrap, { arg: "table", request: "tables", mode: "single" });
    return picker.release;
  },
};
