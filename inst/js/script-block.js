// @ts-check
/**
 * The UI of the script block on js-state blockr.
 *
 * It keeps the widgets of the Shiny version: the code editor of
 * blockr-script.js (Blockr.Script.create), the sentence of sentence.js, and
 * the vanilla widgets of main blockr.ui (legacy-ui.js) for the controls and
 * the gear tray. What R computed in the module server comes from the request
 * `view`: the controls, the sentence's HTML, the editor's marks, completions
 * and footer line.
 *
 * The state is `script` and `values`. The editor submits the script on Run or
 * Cmd/Ctrl-Enter. Each control and each word of the sentence submits its
 * value into `values`, built from the state as the host holds it then.
 */
import { bind, follow } from "@blockr/core/binding";
import Blockr from "./legacy-ui.js";
import "./blockr-script.js";
import "./sentence.js";

export const api = 1;

/**
 * R writes every vector of an answer as an array, a vector of length one
 * included. A length-one array of a scalar becomes the scalar, as jsonlite's
 * auto_unbox wrote what the Shiny version's JS reads.
 * @param {unknown} x
 * @returns {any}
 */
function unbox(x) {
  if (Array.isArray(x)) {
    if (x.length === 1 && (x[0] === null || typeof x[0] !== "object")) return x[0];
    return x.map(unbox);
  }
  if (x && typeof x === "object") {
    return Object.fromEntries(Object.entries(x).map(([k, v]) => [k, unbox(v)]));
  }
  return x;
}

/** @param {unknown} x @returns {any[]} */
const arr = (x) => (x == null ? [] : Array.isArray(x) ? x : [x]);

/**
 * @param {string} tag
 * @param {string} [cls]
 * @returns {HTMLElement}
 */
function h(tag, cls) {
  const node = document.createElement(tag);
  if (cls) node.className = cls;
  return node;
}

/**
 * The values with one control's value set, or taken out for undefined.
 * @param {unknown} values
 * @param {string} name
 * @param {unknown} value
 */
function withValue(values, name, value) {
  const next = values && typeof values === "object" && !Array.isArray(values) ? { ...values } : {};
  if (value === undefined) delete next[name];
  else next[name] = value;
  return next;
}

/**
 * @typedef {Object} Control
 * @property {string} name
 * @property {"select" | "number" | "text" | "flag" | "date"} kind
 * @property {string} label
 * @property {boolean} multiple
 * @property {string[]} [choices]
 * @property {any} default
 * @property {number} [min]
 * @property {number} [max]
 * @property {number} [step]
 * @property {string} [placeholder]
 */

/** @type {import("@blockr/core").BlockModule<{ script: string; values: Record<string, unknown> }>} */
export default {
  render({ el, host }) {
    const root = h("div", "blockr-script-container");
    const gearWrap = h("div", "blockr-script-gear");
    const header = h("div", "blockr-gear-header");
    const sentence = h("div", "blockr-script-sentence-out");
    const gear = /** @type {HTMLButtonElement} */ (h("button", "blockr-gear-btn"));
    gear.type = "button";
    gear.innerHTML = Blockr.icons.gear;
    header.append(sentence, gear);

    const tray = h("div", "blockr-settings blockr-settings--beak blockr-script-tray");
    const frame = h("div", "blockr-script-frame");
    const editorHost = h("div", "blockr-script blockr-script--block");
    const footer = h("div", "blockr-script-footer");
    const status = h("span", "blockr-script-footer__label");
    const actions = h("span", "blockr-script-footer__actions");
    const run = /** @type {HTMLButtonElement} */ (h("button", "btn btn-default blockr-script-btn blockr-script-btn--run"));
    run.type = "button";
    run.textContent = "Run";
    run.title = "Run (⌘/Ctrl + Enter)";
    const start = /** @type {HTMLButtonElement} */ (h("button", "blockr-script-tool blockr-script-start"));
    start.type = "button";
    start.textContent = "Start from";
    start.title = "Replaces the script. Undo brings it back.";
    start.setAttribute("aria-haspopup", "menu");
    actions.append(start, run);
    footer.append(status, actions);
    frame.append(editorHost, footer);
    const block = h("div", "blockr-script-block");
    block.append(frame);
    tray.append(block);
    gearWrap.append(header, tray);

    const params = h("div", "blockr-script-params");
    root.append(gearWrap, params);
    el.replaceChildren(root);

    // ---- the script, in the editor behind the gear ----------------------
    /** The script as the host holds it, which the editor shows unless edited. */
    let committed = "";
    let dirty = false;
    const editor = Blockr.Script.create(editorHost, {
      value: "",
      onChange: (/** @type {string} */ text) => {
        dirty = text !== committed;
        footer.classList.toggle("blockr-script-footer--dirty", dirty);
      },
      onRun: (/** @type {string} */ text) => submitScript(text),
    });
    const script = bind(host, "script", (value) => {
      committed = typeof value === "string" ? value : arr(value).join("\n");
      if (!dirty || editor.getValue() === committed) {
        editor.setValue(committed);
        dirty = false;
        footer.classList.remove("blockr-script-footer--dirty");
      }
    });
    /** @param {string} text */
    const submitScript = (text) => {
      dirty = false;
      footer.classList.remove("blockr-script-footer--dirty");
      void script.commit(text);
    };
    run.addEventListener("click", () => submitScript(editor.getValue()));

    // "Start from": the scripts of the class's request `starters`. A pick
    // replaces the script and runs it, as one edit that undo takes back.
    /** @type {any} */
    let startMenu = null;
    start.addEventListener("click", () => {
      if (startMenu) {
        startMenu.close();
        startMenu = null;
        return;
      }
      void host.request("starters", {}).then((raw) => {
        const list = arr(unbox(raw));
        // The menu shows an option's value, then its label: each starter is
        // named by its label and hint.
        const names = list.map((/** @type {any} */ s) => (s.hint ? `${s.label} \u00b7 ${s.hint}` : String(s.label)));
        startMenu = Blockr.Select.menu(start, {
          mode: "single",
          title: "Start from",
          searchPlaceholder: "Filter",
          options: names.map((/** @type {string} */ n) => ({ value: n, label: "" })),
          selected: null,
          onChange: (/** @type {string} */ v) => {
            const pick = list[names.indexOf(v)];
            if (!pick) return;
            const text = arr(pick.script).join("\n");
            editor.setValue(text);
            submitScript(text);
          },
          onClose: () => {
            startMenu = null;
          },
        });
      });
    });

    const trayHandle = Blockr.gearTray(tray, gear, { label: "Script" });
    // CodeMirror measures wrong while hidden.
    gear.addEventListener("click", () => {
      if (trayHandle.isOpen()) requestAnimationFrame(() => editor.refresh());
    });

    // ---- the words of the sentence --------------------------------------
    const slotKey = `sb-${Blockr.uid()}`;
    const slots = (Blockr.scriptSlots = Blockr.scriptSlots || {});
    /** What each word of the sentence opens, from the band's data-sb-slots. */
    /** @type {Record<string, any>} */
    let slotSpecs = {};
    slots[slotKey] = (/** @type {string} */ arg, /** @type {unknown} */ value) => {
      const kind = slotSpecs[arg] && slotSpecs[arg].kind;
      const v = kind === "number" ? Number(value) : value;
      const values = host.state().values;
      void host.submit({ values: withValue(values, arg, v) });
    };

    // ---- the controls ----------------------------------------------------
    /** @type {import("@blockr/core/binding").Binding[]} */
    let bindings = [];
    /** @type {Array<() => void>} */
    let teardown = [];
    let shownControls = "";

    /** @param {Control} c */
    const field = (c) => {
      const wrap = h("div", `block-input-wrapper blockr-script-field--${c.kind}`);
      const read = (/** @type {any} */ s) => {
        const v = s && s.values ? s.values[c.name] : undefined;
        return v === undefined || v === null ? undefined : v;
      };
      const change = (/** @type {any} */ v, /** @type {any} */ s) => ({ values: withValue(s.values, c.name, v) });
      const label = () => {
        const l = /** @type {HTMLLabelElement} */ (h("label", "control-label blockr-script-field-label"));
        l.textContent = c.label;
        wrap.append(l);
      };

      if (c.kind === "select") {
        const options = arr(c.choices).map((v) => ({ value: String(v), label: String(v) }));
        label();
        const holder = h("div");
        wrap.append(holder);
        if (c.multiple) {
          const sel = Blockr.Select.multi(holder, {
            bordered: true,
            options,
            selected: arr(c.default).map(String),
            onChange: (/** @type {string[]} */ picked) => void b.commit(picked.slice()),
          });
          const b = bind(host, read, change, (v) => {
            sel.updateOptions(options, (v === undefined ? arr(c.default) : arr(v)).map(String));
          });
          bindings.push(b);
          teardown.push(() => sel.destroy?.());
        } else {
          const sel = Blockr.Select.single(holder, {
            bordered: true,
            options,
            selected: c.default == null ? null : String(c.default),
            onChange: (/** @type {string} */ picked) => void b.commit(picked),
          });
          const b = bind(host, read, change, (v) => {
            sel.updateOptions(options, String(v === undefined ? c.default : v));
          });
          bindings.push(b);
          teardown.push(() => sel.destroy?.());
        }
        return wrap;
      }

      if (c.kind === "flag") {
        const spacer = h("label", "blockr-script-field-label blockr-script-field-label--spacer");
        spacer.innerHTML = "&nbsp;";
        wrap.append(spacer);
        const box = Blockr.checkbox(c.label, c.default === true, (/** @type {boolean} */ on) => void b.commit(on));
        const b = bind(host, read, change, (v) => box.set(v === undefined ? c.default === true : v === true));
        wrap.append(box.el);
        bindings.push(b);
        return wrap;
      }

      label();
      const input = /** @type {HTMLInputElement} */ (h("input", "form-control"));
      wrap.append(input);

      if (c.kind === "number") {
        input.type = "number";
        if (c.min != null) input.min = String(c.min);
        if (c.max != null) input.max = String(c.max);
        if (c.step != null) input.step = String(c.step);
        // A number passes through wrong values as it is typed, so it submits
        // on Enter or as the field is left.
        const commit = Blockr.textCommit(input, {
          onCommit: (/** @type {string} */ text) => {
            const n = Number(text);
            if (text === "" || Number.isNaN(n)) return;
            void b.commit(n);
          },
        });
        const b = bind(host, read, change, (v) => commit.sync(String(v === undefined ? c.default : v)));
        bindings.push(b);
        return wrap;
      }

      if (c.kind === "date") {
        input.type = "date";
        input.addEventListener("change", () => {
          if (input.value) void b.commit(input.value);
        });
        const b = bind(host, read, change, (v) => {
          input.value = String(v === undefined ? c.default ?? "" : v);
        });
        bindings.push(b);
        return wrap;
      }

      // text: submits once the user pauses, presses Enter or leaves it.
      input.type = "text";
      if (c.placeholder) input.placeholder = c.placeholder;
      input.addEventListener("input", () => b.type(input.value));
      input.addEventListener("keydown", (e) => {
        if (e.key === "Enter") b.flush();
      });
      input.addEventListener("blur", () => b.flush());
      const b = bind(host, read, change, (v) => {
        input.value = String(v === undefined ? c.default ?? "" : v);
      });
      bindings.push(b);
      return wrap;
    };

    const clearControls = () => {
      for (const b of bindings) b.release();
      for (const t of teardown) t();
      bindings = [];
      teardown = [];
    };

    /** @param {Control[]} controls */
    const drawControls = (controls) => {
      // Drawn again only when the controls change, not with their values,
      // which the bindings show, so a field keeps the focus.
      const key = JSON.stringify(controls);
      if (key === shownControls) return;
      shownControls = key;
      clearControls();
      params.replaceChildren();
      if (!controls.length) return;
      const grid = h("div", "blockr-script-params-grid");
      const wide = controls.some((c) => c.kind === "select" || c.kind === "text");
      grid.classList.add(wide ? "blockr-script-band--wide" : "blockr-script-band--knobs");
      const n = controls.length;
      grid.style.cssText = `--blockr-script-cols:${Math.min(n, 4)}; --blockr-script-cols-3:${Math.min(n, 3)}; --blockr-script-cols-2:${Math.min(n, 2)};`;
      for (const c of controls) grid.append(field(c));
      params.append(grid);
    };

    // ---- what R works out: the request `view` -----------------------------
    const view = follow(host, "view", {
      reads: () => {
        const s = host.state();
        return [s.script ?? null, /** @type {any} */ (s.values ?? null)];
      },
      answer(raw) {
        const answer = unbox(raw);
        if (!answer || typeof answer !== "object") return;

        const html = typeof answer.sentence === "string" ? answer.sentence : "";
        sentence.innerHTML = html;
        const band = sentence.querySelector(".blockr-script-sentence");
        if (band) {
          band.setAttribute("data-sb-input", slotKey);
          try {
            slotSpecs = JSON.parse(band.getAttribute("data-sb-slots") || "{}");
          } catch {
            slotSpecs = {};
          }
        }

        drawControls(arr(answer.controls).map((/** @type {any} */ c) => ({
          ...c,
          choices: arr(c.choices),
          default: c.multiple ? arr(c.default) : c.default,
        })));

        editor.setMarks(arr(answer.marks));
        editor.setWarnings(arr(answer.warnings));
        editor.setCompletions(arr(answer.completions));
        const st = answer.status || {};
        status.textContent = String(st.text ?? "");
        status.title = String(st.text ?? "");
        status.classList.toggle("blockr-script-status--warn", st.warn === true);
      },
    });

    return () => {
      startMenu?.close();
      view.release();
      clearControls();
      script.release();
      delete slots[slotKey];
      editor.destroy();
    };
  },
};
