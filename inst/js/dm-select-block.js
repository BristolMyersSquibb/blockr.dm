// @ts-check
/** The UI of the dm select block: one table picker on the state arg `tables`. */
import { tablePicker } from "./dm-table-picker.js";

export const api = 1;

/** @type {import("@blockr/core").BlockModule<{ tables: string[] }>} */
export default {
  render({ el, host }) {
    const wrap = document.createElement("div");
    wrap.className = "dm-picker-wrap";
    el.replaceChildren(wrap);
    const picker = tablePicker(host, wrap, { arg: "tables", request: "tables", mode: "multi" });
    return picker.release;
  },
};
