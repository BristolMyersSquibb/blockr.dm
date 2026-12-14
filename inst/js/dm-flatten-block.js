// @ts-check
/**
 * The UI of the dm flatten block: the start table, the tables to join on, the
 * join type and whether to follow keys recursively, each tied to its state arg
 * by core's bind(). The include picker leaves out the start table.
 */
import { bind } from "@blockr/core/binding";
import Blockr from "./legacy-ui.js";
import { tablePicker } from "./dm-table-picker.js";

export const api = 1;

const JOINS = [
  { value: "left", label: "Left join" },
  { value: "inner", label: "Inner join" },
  { value: "full", label: "Full join" },
  { value: "right", label: "Right join" },
];

/** @param {string} text */
const label = (text) => {
  const l = document.createElement("label");
  l.className = "dm-flatten-label";
  l.textContent = text;
  return l;
};

/** @type {import("@blockr/core").BlockModule<{ start_table: string; include_tables: string[]; join_type: string; recursive: boolean }>} */
export default {
  render({ el, host }) {
    const card = document.createElement("div");
    card.className = "dm-flatten-card";
    const startWrap = document.createElement("div");
    const includeWrap = document.createElement("div");
    const joinWrap = document.createElement("div");
    startWrap.className = includeWrap.className = joinWrap.className = "dm-picker-wrap";
    const options = document.createElement("div");
    options.className = "blockr-checkbox-row dm-flatten-options";
    card.append(
      label("Start from table"), startWrap,
      label("Include tables (optional)"), includeWrap,
      label("Join type"), joinWrap,
      options,
    );
    el.replaceChildren(card);

    const include = tablePicker(host, includeWrap, {
      arg: "include_tables", request: "tables", mode: "multi",
      placeholder: "All reachable tables",
      exclude: () => {
        const start = host.state().start_table;
        return typeof start === "string" && start ? [start] : [];
      },
    });
    const start = tablePicker(host, startWrap, { arg: "start_table", request: "tables", mode: "single" });
    const offState = host.on("state", () => include.refresh());

    /** @type {import("@blockr/core/binding").Binding | undefined} */
    let joinBinding;
    const join = Blockr.Select.single(joinWrap, {
      bordered: true,
      options: JOINS,
      selected: "left",
      onChange: (/** @type {string} */ v) => { if (v) void joinBinding?.commit(v); },
    });
    joinBinding = bind(host, "join_type", (v) => join.setValue(typeof v === "string" ? v : "left"));

    /** @type {import("@blockr/core/binding").Binding | undefined} */
    let recBinding;
    const box = Blockr.checkbox("Follow keys recursively", true, (/** @type {boolean} */ on) => {
      void recBinding?.commit(on);
    });
    recBinding = bind(host, "recursive", (v) => box.set(v !== false));
    options.appendChild(box.el);

    return () => {
      offState();
      start.release();
      include.release();
      joinBinding?.release();
      recBinding?.release();
      join.destroy?.();
    };
  },
};
