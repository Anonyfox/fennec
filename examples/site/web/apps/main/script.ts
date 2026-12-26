// Foreign JavaScript, or some of one's own that cannot be OCaml: a map, a chart, somebody's widget. It may import what package.json names,
// it is there before the app's own script, and OCaml reaches what it puts on window.

const VERSION: string = "1.0"; // a TS type annotation — esbuild transpiles it away

// expose a vendor API on window (FFI-reachable from a component: Js.Unsafe.global##.fennecVendor)
(window as any).fennecVendor = {
  version: VERSION,
  greet: (who: string): string => `vendor says hi to ${who}`,
};

// an observable side effect, proving the bundle ran (before hydration) — the browser test asserts this
document.documentElement.setAttribute("data-vendor", "ready");
