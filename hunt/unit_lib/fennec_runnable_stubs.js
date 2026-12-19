// fennec-hunt.unit is linked into browser bundles (fur's core depends on it; its test bodies are
// stripped there). The browser never runs a test, so the CPU-wait probe is simply 0.
//Provides: fennec_runnable_ns const
function fennec_runnable_ns(_unit) { return 0; }

//Provides: fennec_hunt_now_ns const
function fennec_hunt_now_ns(_unit) { return 0; }

//Provides: fennec_hunt_cpu_ns const
function fennec_hunt_cpu_ns(_unit) { return 0; }

//Provides: fennec_hunt_isatty_stdout const
function fennec_hunt_isatty_stdout(_unit) { return 0; }

//Provides: fennec_hunt_setenv const
function fennec_hunt_setenv(_k, _v) { return 0; }

//Provides: fennec_hunt_lock_open const
function fennec_hunt_lock_open(_path) { return -1; }

//Provides: fennec_hunt_lock_close const
function fennec_hunt_lock_close(_fd) { return 0; }

//Provides: fennec_hunt_lock const
function fennec_hunt_lock(_fd, _kind, _len) { return 0; }
