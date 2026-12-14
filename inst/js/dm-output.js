// @ts-check
/**
 * The renderer of dm outputs: the Key-lines schematic that R builds as HTML,
 * and below it a page of the table that the user clicks. A click sets the
 * parameter `table`, for which R sends the output again with that page in
 * `preview`. The hover and click wiring is main's dm_keylines_js(), which
 * sent the click to a Shiny input.
 */

export const api = 1;

/**
 * @typedef {{ columns: Array<{ name: string, class: string }>, rows: any[][],
 *   total: number | null, page: number, page_size: number }} Preview
 * @typedef {{ html: string, table: string | null, preview: Preview | null }} DmOutput
 */

/** @type {import("@blockr/core").OutputModule} */
export default {
  render({ el, host }) {
    const draw = () => {
      const out = /** @type {DmOutput | null} */ (/** @type {unknown} */ (host.output()));
      if (!out || typeof out.html !== "string") {
        el.replaceChildren();
        return;
      }
      const params = /** @type {Record<string, any>} */ (host.params() ?? {});
      const selected = typeof params.table === "string" ? params.table : null;

      const container = document.createElement("div");
      container.className = "dm-output-container";
      container.innerHTML = out.html;
      el.replaceChildren(container);

      const root = /** @type {HTMLElement | null} */ (container.querySelector(".dmv-rails2"));
      if (root) wire(root, selected, (id) => {
        host.setParams(id ? { table: id } : {});
      });

      const preview = out.preview;
      if (preview && one(out.table) === selected) {
        container.appendChild(previewTable(preview, (page) => {
          host.setParams({ table: selected, page });
        }));
      }
    };
    draw();
    return host.on("output", draw);
  },
};

/**
 * @param {HTMLElement} root
 * @param {string | null} selected
 * @param {(id: string | null) => void} choose
 */
function wire(root, selected, choose) {
  const sync = () => {
    root.querySelectorAll(".r2row, .r2node").forEach((r) => {
      r.classList.toggle("is-selected", r.getAttribute("data-table") === selected);
    });
    root.classList.toggle("has-selection", !!selected);
  };
  /** @param {string | null} id */
  const pick = (id) => {
    selected = selected === id ? null : id;
    sync();
    choose(selected);
  };
  sync();
  root.querySelectorAll(".r2row").forEach((row) => {
    row.addEventListener("click", () => pick(row.getAttribute("data-table")));
  });
  root.querySelectorAll(".r2key").forEach((chip) => {
    const key = chip.getAttribute("data-key");
    chip.addEventListener("mouseenter", () => {
      root.classList.add("keyhot");
      root.querySelectorAll(".r2wire").forEach((g) => {
        g.classList.toggle("is-hot", g.getAttribute("data-key") === key);
      });
      root.querySelectorAll(".r2row").forEach((rr) => {
        const keys = ` ${rr.getAttribute("data-keys") ?? ""} `;
        rr.classList.toggle("is-member", keys.includes(` ${key} `));
      });
    });
    chip.addEventListener("mouseleave", () => {
      root.classList.remove("keyhot");
      root.querySelectorAll(".r2wire.is-hot").forEach((g) => g.classList.remove("is-hot"));
      root.querySelectorAll(".r2row.is-member").forEach((rr) => rr.classList.remove("is-member"));
    });
    chip.addEventListener("click", (e) => {
      e.stopPropagation();
      const owner = chip.getAttribute("data-owner");
      if (owner) pick(owner);
    });
  });
}

/** @param {any} x */
function one(x) {
  return Array.isArray(x) ? x[0] : x;
}

/**
 * A plain page of the selected table with a pager.
 * @param {Preview} t
 * @param {(page: number) => void} go
 */
function previewTable(p, go) {
  const columns = p.columns.map((c) => ({ name: String(one(c.name)), class: String(one(c.class)) }));
  // A table output nested in another output reaches the client as R's JSON
  // writes a data frame, a row as an object, not as core writes a table output.
  const t = {
    columns,
    rows: p.rows.map((r) => (Array.isArray(r) ? r : columns.map((c) => /** @type {any} */ (r)[c.name] ?? null))),
    total: /** @type {number | null} */ (one(p.total) ?? null),
    page: Number(one(p.page)),
    page_size: Number(one(p.page_size)),
  };
  const wrap = document.createElement("div");
  wrap.className = "dm-table-preview";
  const table = document.createElement("table");
  table.className = "dm-preview-table";
  const head = table.createTHead().insertRow();
  for (const c of t.columns) {
    const th = document.createElement("th");
    th.textContent = c.name;
    head.appendChild(th);
  }
  const body = table.createTBody();
  for (const r of t.rows) {
    const tr = body.insertRow();
    r.forEach((v, i) => {
      const td = tr.insertCell();
      td.textContent = v === null ? "" : typeof v === "object" ? JSON.stringify(v) : String(v);
      if (t.columns[i] && ["numeric", "integer"].includes(t.columns[i].class)) td.className = "num";
    });
  }
  wrap.appendChild(table);

  const last = t.total === null ? null : Math.max(1, Math.ceil(t.total / t.page_size));
  const pager = document.createElement("div");
  pager.className = "dm-preview-pager";
  const first = (t.page - 1) * t.page_size + 1;
  const info = document.createElement("span");
  info.textContent = t.rows.length === 0 ? "No rows"
    : `Rows ${first}–${first + t.rows.length - 1}${t.total === null ? "" : ` of ${t.total}`}`;
  /** @param {string} label @param {number} to @param {boolean} on */
  const btn = (label, to, on) => {
    const b = document.createElement("button");
    b.type = "button";
    b.textContent = label;
    b.disabled = !on;
    b.addEventListener("click", () => go(to));
    return b;
  };
  const more = last === null ? t.rows.length >= t.page_size : t.page < last;
  pager.append(btn("‹", t.page - 1, t.page > 1), info, btn("›", t.page + 1, more));
  wrap.appendChild(pager);
  return wrap;
}
