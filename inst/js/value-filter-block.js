// @ts-check
/** The UI of the value filter block: main's widget, tied to the host. */
import { mountFilter } from "./value-filter-mount.js";

export const api = 1;

/** @type {import("@blockr/core").BlockModule<{ state: any }>} */
export default {
  render({ el, host }) {
    return mountFilter(host, el).release;
  },
};
