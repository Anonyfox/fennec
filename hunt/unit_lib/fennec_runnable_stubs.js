// fennec-hunt.unit is linked into browser bundles (fur's core depends on it; its test bodies are
// stripped there). The browser never runs a test, so the CPU-wait probe is simply 0.
//Provides: fennec_runnable_ns const
function fennec_runnable_ns(_unit) { return 0; }
