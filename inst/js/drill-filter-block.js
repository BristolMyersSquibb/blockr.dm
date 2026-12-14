// @ts-check
/**
 * The UI of the drill filter block: the value filter's widget, and below it
 * a note naming each claimed column that no table of the dm carries, from the
 * request `unresolved`.
 */
import { follow } from "@blockr/core/binding";
import { entryOf, mountFilter } from "./value-filter-mount.js";

export const api = 1;

/** @type {import("@blockr/core").BlockModule<{ state: any }>} */
export default {
  render({ el, host }) {
    const wrap = document.createElement("div");
    const body = document.createElement("div");
    const note = document.createElement("div");
    note.className = "drill-filter-note";
    note.style.display = "none";
    wrap.append(body, note);
    el.replaceChildren(wrap);
    const filter = mountFilter(host, body, {
      async resolve(state) {
        const answer = await host.request("resolved", { state }, { notifier: () => {} });
        return Array.isArray(answer) ? answer.map(entryOf) : null;
      },
    });
    const unresolved = follow(host, "unresolved", {
      reads: () => host.state().state ?? null,
      answer(answer) {
        const cols = [...new Set(Array.isArray(answer) ? answer.map(String) : [])];
        note.style.display = cols.length ? "" : "none";
        note.replaceChildren();
        if (!cols.length) return;
        const head = document.createElement("span");
        head.className = "drill-filter-note-head";
        head.textContent = `Not filtered: ${cols.join(", ")}`;
        const hint = document.createElement("span");
        hint.className = "drill-filter-note-hint";
        hint.textContent = cols.length === 1
          ? "No table in this data model has that column."
          : "No table in this data model has those columns.";
        note.append(head, hint);
      },
    });
    return () => {
      unresolved.release();
      filter.release();
    };
  },
};
