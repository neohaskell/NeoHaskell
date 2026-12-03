const REPORTED_ERROR_OFFSET: i32 = 80;

fn main() {
    let mut args = std::env::args_os().skip(1);
    let bootstrap = std::env::var_os("NEO_BOOTSTRAP_STATUS").is_some_and(|mode| mode == "1")
        && args.next().is_some_and(|arg| arg == "install")
        && args.next().is_some_and(|arg| arg == "--candidate-locator");
    let code = neo_lifecycle::run().code();
    std::process::exit(match (bootstrap, code) {
        (true, 1 | 2) => REPORTED_ERROR_OFFSET + code,
        _ => code,
    });
}
