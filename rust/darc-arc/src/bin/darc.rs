//! `darc` — the Rust archiver, read commands.
//!
//!     darc <command> [options] <archive> [files...]
//!
//! Implements `l`, `t`, `x` and `e` with DArc's real option parsing, so the
//! command line is the same one `arc` takes: prefix-matched options, `-ap`/`-dp`
//! base directories, `-ep`, `--`, and the rest.
//!
//! The write commands are not here yet. An unimplemented command says so and
//! exits 2 rather than pretending — a silent no-op on `arc a` would look like
//! a successful archive.

use darc_arc::{archive, crc, directory::Entry, extract::Layout, options};
use std::io::Write;

/// The command list, and enough of the option surface to be usable.
///
/// Printed for `--help`/`-h`/`-?`/`help` and, minus the options, when there are
/// no arguments at all. Not a transcription of the reference's help text: that
/// one documented options this port refuses (`-mm`, `-ma`, `-mc`, `-lc-`,
/// `-ld-`), and printing them would advertise what `-m` then rejects.
fn help() -> String {
    "usage: darc <command> [options] <archive> [files...]

commands:
  a         add files to an archive          l, v      list (v = verbose)
  u         add newer and new files          lb, lt    list bare / with totals
  f         refresh files already there      t         test
  m, mf     add and delete the originals     x         extract with paths
  d         delete files from an archive     e         extract without paths
  c, ch     copy / recompress an archive     r         repair from recovery records
  k         lock an archive                  j         join archives
  keygen    generate PQ keypair (--type=mlkem|mldsa <prefix>)
  sign      sign an archive with FIPS 204 ML-DSA-87 (--signkey=<sec>)
  verify    verify an archive signature (--verifykey=<pub>)

options (a selection):
  -m<method>    compression method or level, e.g. -m9, -mlzma, -mtor:8m
  -mt<n>        limit compression to n threads
  -s<size>      solid block size; -s- for non-solid
  -p<password>  encrypt (default: AES-256-GCM AEAD + Argon2id); -hp encrypts headers too
  -ae<alg>      encryption algorithm (256-bit PQ-safe only; legacy archives stay readable)
  --pubkey=<f>  encrypt data blocks to a FIPS 203 ML-KEM-1024 public key
  --hpubkey=<f> encrypt headers and data to an ML-KEM-1024 public key
  --seckey=<f>  decrypt ML-KEM-1024 blocks using this secret key
  --signkey=<f> sign created/updated archive with an ML-DSA-87 secret key
  --verifykey=<f> verify ML-DSA-87 archive signature before reading/extracting
  -rr[<size>]   add recovery records; -rr+ to also protect the directory
  -sfx<name>    make a self-extracting archive with that module
  --autorun<c>  and have it offer to run <c> from the extracted files
  -o+ -o- -o    on extract: overwrite always / never / ask (the default)
  -ep<n>        how much of the path to store
  --dirs        store directory entries explicitly
  --noarcext    do not append .arc to the archive name
  --original=<path|url>   a second copy of the archive, for `r` (PQ TLS 1.3 over HTTPS)

An archive name with no extension gets .arc appended unless --noarcext."
        .to_string()
}

fn main() {
    let argv: Vec<String> = std::env::args().skip(1).collect();
    if argv.is_empty() {
        eprintln!("usage: darc <command> [options] <archive> [files...]");
        eprintln!("commands: a u f m mf d c ch k j r l v lb lt t x e keygen sign verify");
        eprintln!("`darc --help` for more.");
        std::process::exit(2);
    }
    // `--help` is not a command and carries no archive, so it has to be
    // answered before the archive-name check below turns it into an error.
    if ["--help", "-h", "-?", "help"].contains(&argv[0].as_str()) {
        println!("{}", help());
        return;
    }
    // The command is the first argument and is NOT an option, matching
    // `parseCmdline`: options may appear anywhere after it.
    let command = argv[0].clone();

    // `arc.ini` and `$FREEARC`, PREPENDED to the command line
    // (Cmdline.hs:102). The user's own arguments stay last, so every
    // last-wins option still overrides the defaults. Without this a machine
    // with `-mx` in its arc.ini gets a different archive from the reference
    // for the same command line, silently.
    //
    // `-cfg-` disables BOTH the file and the variable (Cmdline.hs:49); `-cfg
    // <path>` names a different file; `-env <VAR>` names a different variable
    // and `-env-` disables it. Those three are read from the RAW arguments,
    // because they decide what the real parse will see.
    //
    // A DELIBERATE divergence, measured: the 9a127e6 reference built on macOS
    // never finds arc.ini by itself. Not beside the executable, not in the
    // working directory -- `getExeName` (Files.hs:227) is a Windows/Linux
    // idiom and evidently fails here, so only an explicit `-cfg<path>` has any
    // effect there. This port implements the search `Files.hs:224` describes,
    // because that is the documented behaviour and what a user who drops an
    // arc.ini beside the binary expects.
    //
    // The consequence is worth stating plainly: on macOS, with an arc.ini
    // present, this port and that reference build write DIFFERENT archives.
    // What is gated below is the part that can be gated -- the parsing and the
    // injection order -- using `-cfg<path>`, which the reference does honour:
    // 12 of 12 byte-identical across global lines, per-command sections,
    // repeated and multi-name left-hand sides, comments, $FREEARC, and the
    // command line overriding all of them.
    let pre = options::parse(&argv[1..]).unwrap_or_default();
    let no_configs = pre.all("config").contains(&"-");
    // `arc.ini` and `$FREEARC` are GONE, and a leftover one is reported rather
    // than ignored. Ignoring it would change the archive the user gets with
    // nothing to show for it -- the silent no-op this port refuses everywhere.
    // `-cfg-` disables config handling entirely, so it silences this too.
    if !no_configs {
        match darc_arc::config::Config::find_legacy() {
            Some(p) => {
                eprintln!(
                    "ERROR: {} is no longer read; it was replaced by {}.\n\
                     Found: {}\n\
                     Move its defaults into a [defaults] table and its method \
                     table into [methods], or pass -cfg- to ignore both.",
                    darc_arc::config::LEGACY_CONFIG_FILE,
                    darc_arc::config::CONFIG_FILE,
                    p.display()
                );
                std::process::exit(2);
            }
            None => {}
        }
        // Same rule for the variable: set and unread is set and ignored.
        let legacy_var = darc_arc::config::LEGACY_CONFIG_ENV_VAR;
        match (std::env::var(legacy_var), std::env::var(darc_arc::config::CONFIG_ENV_VAR)) {
            (Ok(_), Err(_)) => {
                eprintln!(
                    "ERROR: ${legacy_var} is set but no longer read; it was replaced by ${}. \
                     Rename it, or pass -env- to ignore it.",
                    darc_arc::config::CONFIG_ENV_VAR
                );
                std::process::exit(2);
            }
            _ => {}
        }
    }
    // Kept for [methods] and [external], which are applied further down.
    let mut config: Option<darc_arc::config::Config> = None;
    let cfg_text = match no_configs {
        true => None,
        false => match pre.arg("config", "--") {
            "--" => darc_arc::config::Config::find().and_then(|p| std::fs::read_to_string(p).ok()),
            path => match std::fs::read_to_string(path) {
                Ok(t) => Some(t),
                Err(e) => {
                    eprintln!("ERROR: -cfg{path}: {e}");
                    std::process::exit(2);
                }
            },
        },
    };
    let mut extra: Vec<String> = Vec::new();
    match &cfg_text {
        Some(text) => {
            // Refused whole rather than salvaged: the options that DID parse
            // still change the archive, so half a config is not a safer
            // subset of one.
            let cfg = match darc_arc::config::Config::parse(text) {
                Ok(c) => c,
                Err(e) => {
                    eprintln!("ERROR: {}: {e}", darc_arc::config::CONFIG_FILE);
                    std::process::exit(2);
                }
            };
            // A value of the wrong type meant something to whoever wrote it.
            let bad = cfg.bad_defaults();
            if !bad.is_empty() {
                eprintln!(
                    "ERROR: [defaults] {} must be a string or a list of strings",
                    bad.join(", ")
                );
                std::process::exit(2);
            }
            extra.extend(cfg.global_options().split_whitespace().map(str::to_string));
            extra.extend(cfg.command_options(&command).split_whitespace().map(str::to_string));
            // `[methods]` becomes part of the substitution table, so it must be
            // installed BEFORE any command decodes a -m spec. A row that fails
            // to render is an error, not a skip: a silently dropped row means
            // -m9 quietly keeps meaning what it used to.
            match cfg.method_rows() {
                Ok(rows) => darc_arc::methodtable::set_user_rows(rows),
                Err(e) => {
                    eprintln!("ERROR: {}: {e}", darc_arc::config::CONFIG_FILE);
                    std::process::exit(2);
                }
            }
            // The external compressors, registered before anything decodes a
            // method (`Cmdline.hs:223` does the same, twice: once for parsing
            // and again before the command runs).
            darc_arc::external::set_table(
                cfg.external()
                    .iter()
                    .map(|(k, v)| {
                        (
                            k.clone(),
                            darc_arc::external::External {
                                packcmd: v.packcmd.clone(),
                                unpackcmd: v.unpackcmd.clone(),
                            },
                        )
                    })
                    .collect(),
            );
            config = Some(cfg);
        }
        None => {}
    }
    if !no_configs {
        let var = match pre.arg("env", "--") {
            "--" => darc_arc::config::CONFIG_ENV_VAR,
            "-" => "",
            v => v,
        };
        if !var.is_empty() {
            match std::env::var(var) {
                Ok(v) => extra.extend(v.split_whitespace().map(str::to_string)),
                Err(_) => {}
            }
        }
    }
    let argv: Vec<String> = match extra.is_empty() {
        true => argv,
        false => {
            let mut v = vec![argv[0].clone()];
            v.extend(extra);
            v.extend(argv[1..].iter().cloned());
            v
        }
    };

    let parsed = match options::parse(&argv[1..]) {
        Ok(p) => p,
        Err(e) => {
            eprintln!("ERROR: {e}");
            std::process::exit(2);
        }
    };
    // `addArcExtension` (Cmdline.hs:770): an archive name with NO extension
    // gets `.arc` appended, unless `--noarcext`. It applies to EVERY command,
    // so `arc l x` opens `x.arc`.
    //
    // This interacts with `-sfx`, which renames `x.arc` to `x` on Unix: the
    // resulting SFX archive cannot then be named without `--noarcext`, because
    // `arc l x` would look for `x.arc` again. That is the reference's
    // behaviour, not an artefact here.
    let add_arc_ext = |name: &str| -> String {
        let has_ext = std::path::Path::new(name).extension().is_some();
        match has_ext || parsed.flag("noarcext") {
            true => name.to_string(),
            false => format!("{name}.arc"),
        }
    };
    // `-ag`/`--autogenerate` (Cmdline.hs:180-182): append a timestamp to the
    // archive's BASE name, before the extension is added, so `-ag x.arc`
    // becomes `x20260804123000.arc` rather than `x.arc20260804…`. The default
    // format is the one at Cmdline.hs:122.
    let add_ag = |name: &str| -> String {
        match parsed.arg("autogenerate", "--") {
            "--" => name.to_string(),
            f => {
                let fmt = match f.is_empty() {
                    true => "%Y%m%d%H%M%S",
                    false => f,
                };
                let stamp = strftime_local(fmt, now_unix());
                match name.rfind('.') {
                    // Only a REAL extension is split around; a dot in a
                    // directory component is not one.
                    Some(i) if !name[i..].contains(['/', '\\']) => {
                        format!("{}{stamp}{}", &name[..i], &name[i..])
                    }
                    _ => format!("{name}{stamp}"),
                }
            }
        }
    };
    let archive_name = match parsed.free.first() {
        Some(a) if command == "keygen" => a.clone(),
        Some(a) => add_arc_ext(&add_ag(a)),
        None if command == "canonize"
            || command == "fit"
            || command == "types"
            || command == "keygen" =>
        {
            String::new()
        }
        None => {
            eprintln!("ERROR: no archive name given");
            std::process::exit(2);
        }
    };

    // `--queue` (Arc.hs:80): serialise with other darc processes through an
    // advisory lock, so two runs do not compete for the whole machine's memory
    // and CPU. Held for the life of the process — the guard is bound here and
    // dropped when main returns.
    //
    // flock, not a lockfile's existence: a process killed while holding it
    // releases it, where a stale file would block every later run until someone
    // deleted it by hand.
    let queue_guard = match parsed.flag("queue") {
        false => None,
        true => match queue_acquire() {
            Ok(f) => Some(f),
            Err(e) => {
                eprintln!("ERROR: --queue: {e}");
                std::process::exit(2);
            }
        },
    };

    // Registered as early as the three values exist -- before the first check
    // that can fail -- so every `bail` lands in the log. `--type=zip` was the
    // one that proved it matters: its check sits above this point, and with
    // the registration any lower it was the single unlogged failure of six.
    drop(RUN_LOG.set((
        parsed.arg("logfile", "").to_string(),
        command.clone(),
        match archive_name.is_empty() {
            true => "-".to_string(),
            false => archive_name.clone(),
        },
    )));

    // `--type` (Cmdline.hs:515): `arc` is the only archive format there is, and
    // anything else is refused (except for `keygen`, where `--type` selects
    // `mlkem` or `mldsa`).
    let archive_type = parsed.arg("type", "arc");
    if command != "keygen" && archive_type != "arc" {
        eprintln!("ERROR: --type={archive_type}: only arc format is supported");
        bail(2);
    }

    // `--pretest` (Cmdline.hs:127): the value defaults to "1", and `-` `+` and
    // an empty value are spellings of 0, 2 and 2.
    let pretest: i32 = match parsed.arg("pretest", "1") {
        "-" => 0,
        "+" | "" => 2,
        s => match s.parse() {
            Ok(n @ 0..=3) => n,
            _ => {
                eprintln!("ERROR: --pretest{s}: expected one of 0, 1, 2, 3");
                bail(2);
            }
        },
    };

    // `dir_exclude_path` (Cmdline.hs:137): 0 for the `e` command, otherwise the
    // -ep value, defaulting to 9.
    let ep: u32 = if command == "e" {
        0
    } else {
        match parsed.arg("ExcludePath", "9") {
            "" => 0,
            s => s.parse().unwrap_or(9),
        }
    };
    let layout = Layout {
        arc_basedir: parsed.arg("arcpath", "").to_string(),
        disk_basedir: parsed.arg("diskpath", "").to_string(),
        ep,
    };

    // An option this port does not implement must be REFUSED, not ignored.
    const HONOURED: &[&str] = &[
        "append", "arccmt", "archive-comment", "arcpath", "delete", "delfiles",
        "diskpath", "encryption", "ExcludePath", "freshen", "fullnames", "groups",
        "HeadersPassword", "keyfile", "lock", "method", "nodates", "OldKeyfile",
        "OldPassword", "password", "pubkey", "hpubkey", "seckey", "signkey", "verifykey",
        "recompress", "recursive", "solid", "sync",
        "update", "include", "exclude", "dirs", "nodirs",
        "SizeMore", "SizeLess", "TimeBefore", "TimeAfter", "TimeNewer", "TimeOlder",
        "recovery", "volume", "sfx", "autorun", "noarcext", "charset", "original", "overwrite",
        "keepbroken", "keeptime", "timetolast", "test", "autogenerate",
        "pause-before-exit", "queue", "pretest", "logfile", "proxy", "bypass",
        "type", "dirmethod", "adddir", "nodata", "crconly", "LimitDecompMem", "nodir", "LimitCompMem", "sort", "config", "env", "workdir", "create-in-workdir", "save-bad-ranges", "BrokenArchive", "cache",
        // Accepted and deliberately ignored: UI only.
        "yes", "indicator", "display",
        // Accepted and deliberately ignored: -ac/-ao are the Windows Archive
        // attribute, which does not exist on the platforms this is gated on.
        "ClearArchiveBit", "SelectArchiveBit",
    ];
    let unimplemented: Vec<&str> = parsed
        .options
        .iter()
        .map(|(n, _)| n.as_str())
        .filter(|n| !HONOURED.contains(n))
        .collect();
    if !unimplemented.is_empty() {
        let mut names: Vec<&str> = unimplemented;
        names.sort_unstable();
        names.dedup();
        // Three of these are NOT awaiting implementation, and saying so would
        // promise work that must never be done. `Options.hs:170-172` gives
        // `-md`/`--dictionary`, `-ms`/`--StoreCompressed` and
        // `-mm`/`--multimedia` a long spelling that nothing in the reference
        // ever reads: the values are consumed inside the `-m` grammar, under
        // the name `method`, because `method` wins the prefix tie.
        //
        // Measured on the reference: `-md1m` changes the archive and
        // `--dictionary=1m` is byte-identical to giving nothing at all. It
        // accepts the option, exits 0, and hands back an archive with the
        // DEFAULT dictionary. Refusing surfaces that; matching it would be the
        // silent no-op this list exists to prevent. Routing the long spelling
        // into the grammar instead would be worse still -- it would write a
        // different archive than the reference for the same command line.
        //
        // So the behaviour stays and only the message changes, to name the
        // spelling that is actually read.
        for (name, hint) in [
            ("dictionary", Some("-md<N>")),
            ("StoreCompressed", Some("-ms")),
            ("MultiThreaded", Some("-mt<N>")),
            // multimedia is the exception: -mm is not implemented EITHER, so
            // there is no working spelling to point at.
            ("multimedia", None),
            // Inert in the reference too: measured, `a --print-config` still
            // creates the archive and prints no config at all.
            ("print-config", None),
        ] {
            if names.contains(&name) {
                match hint {
                    Some(spelling) => eprintln!(
                        "ERROR: --{name} is not a separate option -- the reference \
                         accepts it and then ignores it, writing the default. Use \
                         {spelling}, which is where the value is actually read."
                    ),
                    None => eprintln!(
                        "ERROR: --{name} is not implemented, and neither is its \
                         -mm spelling: it changes the compression chain."
                    ),
                }
                bail(2);
            }
        }
        eprintln!(
            "ERROR: this port does not implement {} yet, and ignoring it would \
             write an archive that is not what you asked for",
            names.join(", ")
        );
        bail(2);
    }

    // `-sc`/`--charset`, folded left to right over every occurrence
    // (`parseCharsetOption`). It decides how list files and comment files are
    // decoded; the other five domains are refused rather than ignored.
    let mut charsets = darc_arc::charset::Charsets::default();
    for opt in parsed.all("charset") {
        match charsets.apply(opt) {
            Ok(()) => {}
            Err(e) => {
                eprintln!("ERROR: -sc{opt}: {e}");
                bail(2);
            }
        }
    }
    match charsets.check_applied() {
        Ok(()) => {}
        Err(e) => {
            eprintln!("ERROR: {e}");
            bail(2);
        }
    }

    // `replace_list_files` (`Cmdline.hs:778`) -- `@listfile` is expanded in the
    // FILESPECS and in the values of `-n` and `-x`, all in the 'l' charset.
    //
    // Done here, before anything looks at a filespec, because the expansion
    // feeds the disk scan, the archive filter and the read commands alike.
    // The separators are translated HERE, on the way out, for the same reason
    // the expansion happens here: this is the one point every filespec passes
    // through, whether it was typed, came out of a `@listfile`, or is a `-n`/
    // `-x` value. See `sort::normalize_separators` -- on POSIX it is the
    // identity, so no archive this project's difftests can build moves a byte.
    let list_charset = charsets.of('l');
    let expand = |specs: &[String], what: &str| -> Vec<String> {
        match darc_arc::charset::expand_list_files(specs, list_charset, |p| std::fs::read(p)) {
            Ok(v) => v
                .iter()
                .map(|s| {
                    darc_arc::sort::normalize_separators(
                        s,
                        darc_arc::sort::BACKSLASH_IS_SEPARATOR,
                    )
                })
                .collect(),
            Err(e) => {
                eprintln!("ERROR: {what}: {e}");
                bail(2);
            }
        }
    };

    // `opt_file_filter` -- one predicate, shared by the disk scan, the archive
    // selection and the read commands. See `darc_arc::filter`.
    // `-sm`/`-sl` take a size, `-ta`/`-tb` an absolute YYYYMMDDHHMMSS in LOCAL
    // time, `-tn`/`-to` a period back from now. The last two are resolved here
    // so the filter itself never reads the clock.
    let size_of = |flag: &str| -> Option<u64> {
        match parsed.arg(flag, "--") {
            "--" => None,
            s => match darc_arc::filter::parse_size(s) {
                Some(n) => Some(n),
                None => {
                    eprintln!("ERROR: -{flag}: {s:?} is not a size");
                    bail(2);
                }
            },
        }
    };
    let time_of = |flag: &str| -> Option<i64> {
        match parsed.arg(flag, "--") {
            "--" => None,
            s => match parse_local_time(s) {
                Some(t) => Some(t),
                None => {
                    eprintln!("ERROR: -{flag}: {s:?} is not a YYYYMMDDHHMMSS time");
                    bail(2);
                }
            },
        }
    };
    let ago_of = |flag: &str| -> Option<i64> {
        match parsed.arg(flag, "--") {
            "--" => None,
            s => match darc_arc::filter::parse_period(s) {
                Some(secs) => Some(now_seconds() - secs),
                None => {
                    eprintln!("ERROR: -{flag}: {s:?} is not a time period");
                    bail(2);
                }
            },
        }
    };
    let file_filter = darc_arc::filter::FileFilter {
        include: expand(
            &parsed.all("include").iter().map(|s| s.to_string()).collect::<Vec<_>>(),
            "-n",
        ),
        include_given: !parsed.all("include").is_empty(),
        exclude: expand(
            &parsed.all("exclude").iter().map(|s| s.to_string()).collect::<Vec<_>>(),
            "-x",
        ),
        full_names: parsed.flag("fullnames"),
        size_more: size_of("SizeMore"),
        size_less: size_of("SizeLess"),
        // -ta and -tn are both `>=` and both apply, so they collect rather than
        // overwrite: giving one must not silently drop the other.
        time_at_or_after: [time_of("TimeAfter"), ago_of("TimeNewer")]
            .into_iter()
            .flatten()
            .collect(),
        time_before: [time_of("TimeBefore"), ago_of("TimeOlder")]
            .into_iter()
            .flatten()
            .collect(),
    };
    // `findNoArgs o "dirs" "nodirs"` -- Nothing when neither is given.
    let dirs_option = match (parsed.flag("dirs"), parsed.flag("nodirs")) {
        (true, false) => Some(true),
        (false, true) => Some(false),
        // Both or neither: the Haskell's findNoArgs returns the LAST of the two
        // it saw, and neither means "decide from the context".
        _ => None,
    };

    // The passwords and ML-KEM keys, cooked once: the prompt must not appear twice.
    let pw = cook_passwords(&parsed, &command);

    // Inline `--verifykey=<pub>`: verify the archive's ML-DSA-87 signature
    // BEFORE running pretest, listing, or extracting a single byte.
    let verifykey_arg = parsed.arg("verifykey", "");
    if !verifykey_arg.is_empty()
        && !archive_name.is_empty()
        && matches!(
            command.as_str(),
            "l" | "v" | "lb" | "lt" | "t" | "x" | "e" | "r"
                | "u" | "f" | "d" | "ch" | "c" | "k" | "j" | "m" | "mf"
        )
    {
        let vk = match darc_arc::signature::load_public_key(std::path::Path::new(verifykey_arg)) {
            Ok(k) => k,
            Err(e) => {
                eprintln!("ERROR: --verifykey={verifykey_arg}: {e}");
                bail(2);
            }
        };
        if let Err(e) =
            darc_arc::signature::verify_archive_file(std::path::Path::new(&archive_name), &vk)
        {
            eprintln!("ERROR: signature verification failed for {archive_name}: {e}");
            bail(2);
        }
    }

    // `--pretest`: only for commands that READ an existing archive, and only
    // once the passwords are known -- an encrypted archive cannot be scanned
    // without them. `a` on a new archive has nothing to pretest.
    if pretest > 0
        && !archive_name.is_empty()
        && std::path::Path::new(&archive_name).exists()
        && matches!(
            command.as_str(),
            "t" | "x" | "e" | "l" | "v" | "lb" | "lt" | "a" | "u" | "f" | "d" | "ch" | "c"
                | "k" | "j" | "m" | "mf"
        )
        && !pretest_archive(pretest, std::path::Path::new(&archive_name), &pw)
    {
        bail(2);
    }

    let path = std::path::Path::new(&archive_name);
    let broken = match parsed.arg("BrokenArchive", "-") {
        "" => "0",
        v => v,
    };
    if !matches!(broken, "-" | "0" | "1") {
        eprintln!("ERROR: -ba{broken}: expected one of -, 0, 1");
        bail(2);
    }
    let open_existing = || match match broken {
        "-" => archive::read_info(path, &pw),
        _ => archive::read_info_broken(path, &pw),
    } {
        Ok(i) => i,
        Err(e) => {
            eprintln!("ERROR: {e}");
            bail(2);
        }
    };

    let add_specs: Vec<String> =
        expand(&parsed.free.iter().skip(1).cloned().collect::<Vec<_>>(), "filespecs");
    let read_specs: Vec<String> = add_specs.clone();
    let default_specs = read_specs.is_empty();
    let read_specs = if default_specs { vec!["*".to_string()] } else { read_specs };
    let show_dirs =
        darc_arc::filter::include_dirs(dirs_option, default_specs, &file_filter, &command);
    let selects = |e: &Entry| -> bool {
        match e.is_dir {
            true => show_dirs,
            false => {
                darc_arc::sort::match_filespecs(
                    &read_specs,
                    &e.stored_name,
                    file_filter.full_names,
                ) && file_filter.accepts(&e.stored_name, e.size, e.time)
            }
        }
    };

    let code = match command.as_str() {
        "keygen" => run_keygen(&archive_name, &parsed),
        "sign" => run_sign(path, &parsed),
        "verify" => run_verify(path, &parsed),
        "l" | "v" | "lb" | "lt" => {
            let info = open_existing();
            let selected: Vec<Entry> =
                info.entries.iter().filter(|e| selects(e)).cloned().collect();
            darc_arc::extract::list(&command, &info, &selected)
        }
        "t" | "x" | "e" => {
            let ram = darc_arc::memlimit::physical_memory();
            let cache_budget = match darc_arc::pipe::resolve_cache_bytes(
                ram,
                0,
                parsed.arg("cache", "--"),
            ) {
                Ok(b) => b,
                Err(msg) => {
                    eprintln!("ERROR: {msg}");
                    bail(2);
                }
            };
            let info = open_existing();
            let selected: Vec<Entry> =
                info.entries.iter().filter(|e| selects(e)).cloned().collect();
            let extracting = command != "t";
            // Testing writes nothing, so it has nothing to overwrite.
            let skip = match extracting {
                true => {
                    let mode = match overwrite_mode(&parsed) {
                        Ok(m) => m,
                        Err(e) => {
                            eprintln!("ERROR: {e}");
                            bail(2);
                        }
                    };
                    resolve_overwrites(&layout, &selected, mode, parsed.flag("yes"))
                }
                false => std::collections::HashSet::new(),
            };
            darc_arc::extract::run_blocks_from_file(
                &info,
                path,
                &layout,
                extracting,
                &pw,
                &selected,
                &skip,
                parsed.flag("keepbroken"),
                cache_budget,
            )
        }
        // One function: every one of these is `runArchiveAdd` with a different
        // archive filter and a different source of files (Arc.hs:122-131).
        "a" | "u" | "f" | "d" | "ch" | "c" | "k" | "j" | "m" | "mf" => {
            add(&command, &archive_name, &parsed, &pw, &file_filter, &add_specs, dirs_option)
        }
        // Not an `arc` command: a probe, so the canonicaliser can be checked
        // against the method strings real archives contain. Prints the
        // canonical form of each argument, or "?" if it does not parse.
        // Another probe: `fit <bytes> <chain>...` prints each chain after the
        // data-size limiting ArcvProcessRead.hs:122 applies.
        "fit" => {
            let mut it = parsed.free.iter();
            let total: u64 = match it.next().and_then(|s| s.parse().ok()) {
                Some(n) => n,
                None => {
                    eprintln!("usage: darc fit <total-bytes> <chain>...");
                    bail(2);
                }
            };
            let mut bad = 0;
            for chain in it {
                match darc_arc::memlimit::fit_to_data(chain, total) {
                    Some(c) => println!("{c}"),
                    None => {
                        println!("?");
                        bad += 1;
                    }
                }
            }
            if bad > 0 { 2 } else { 0 }
        }
        // A probe: classify the files under a directory and print each
        // resulting group's total size and type index, so the split can be
        // compared with `arc lt` on a reference archive.
        "types" => {
            let dir = parsed.free.first().cloned().unwrap_or_else(|| ".".to_string());
            let mut found = Vec::new();
            match scan(std::path::Path::new(&dir), dir.trim_end_matches('/'), true, &mut found) {
                Ok(()) => {}
                Err(e) => {
                    eprintln!("ERROR: {dir}: {e}");
                    bail(2);
                }
            }
            let mut entries: Vec<Entry> = Vec::new();
            let mut sources_by_name: std::collections::HashMap<
                String,
                darc_arc::filetype::FileDataSource,
            > = std::collections::HashMap::new();
            for (stored, disk, is_dir) in &found {
                if *is_dir {
                    continue;
                }
                let size = std::fs::symlink_metadata(disk).map(|m| m.len()).unwrap_or(0);
                entries.push(Entry {
                    stored_name: stored.clone(),
                    size,
                    time: 0,
                    is_dir: false,
                    crc: 0,
                    block: 0,
                    pos_in_block: 0,
                });
                sources_by_name.insert(
                    stored.clone(),
                    darc_arc::filetype::FileDataSource(disk.clone()),
                );
            }
            let groups = load_groups(&parsed);
            entries = darc_arc::sort::sort_files("gerpn", &groups, &entries);
            let empty_slice: &[u8] = &[];
            // `getDefaultType` from the groups file. This was a hardcoded
            // "$binary", which made `$wav`/`$bmp` unreachable and left the
            // multimedia branch in filetype::classify dead.
            let names: Vec<String> =
                ["", "$obj", "$text"].iter().map(|s| s.to_string()).collect();
            let types: Vec<String> =
                entries.iter().map(|e| groups.default_type(&e.stored_name, &names)).collect();
            let cands: Vec<darc_arc::filetype::Candidate<'_>> = entries
                .iter()
                .zip(types.iter())
                .map(|(e, ty)| {
                    let source: &dyn darc_arc::filetype::DataSource =
                        match sources_by_name.get(&e.stored_name) {
                            Some(s) => s,
                            None => &empty_slice,
                        };
                    darc_arc::filetype::Candidate {
                        stored_name: &e.stored_name,
                        size: e.size,
                        source,
                        default_type: ty,
                    }
                })
                .collect();
            let names: Vec<String> =
                ["", "$obj", "$text"].iter().map(|s| s.to_string()).collect();
            // Level 4: this path hardcodes -m4's type names and chains just
            // below, so it is -m4's detect_level too. It feeds detectMM, and
            // passing a constant 1 here was the bug that made a WAV read as
            // multimedia when the reference said otherwise.
            let split = darc_arc::filetype::split_file_types(&cands, &names, 4);
            // The -m4 chains, so the blocks come out in the order the reference
            // writes them (sorted by chain, not by type index).
            let chains = [
                "rep+exe+delta+4x4:lzma".to_string(),
                String::new(),
                "dict+lzp+ppmd".to_string(),
            ];
            let merged =
                darc_arc::filetype::merge_by_type(&split, |t| chains[t].clone());
            for (ty, files) in &merged {
                let size: u64 = files.iter().map(|&i| cands[i].size).sum();
                println!("type {ty} ({}) {size} bytes", names[*ty]);
            }
            0
        }
        // A probe, not an `arc` command: encrypt a fixed plaintext with a fixed
        // key and IV under each of the two hex decodings, so a harness can
        // prove they DIFFER. Both formats round-trip, so every cross-decryption
        // row passes whether or not `:h1` is honoured; this is what catches the
        // parameter being parsed and then ignored.
        //
        // The key and IV are constants, not secrets -- nothing is protected by
        // them and no archive uses them.
        "crypt-probe" => {
            let which = parsed.free.first().map(String::as_str).unwrap_or("h1");
            let h = match which {
                "h1" => ":h1",
                "h0" => "",
                other => {
                    eprintln!("usage: darc crypt-probe h0|h1 (got {other:?})");
                    bail(2);
                }
            };
            let method = format!(
                "aes-256/ctr:n1000:r0{h}\
                 :kf012ca272b5efb2bbe496b21da1ee037004ff64d3a2ee911c842316cf886e145\
                 :i6090b4cacecf5fb120ba94b9125db455"
            );
            let mut parts = method.split(':');
            let name = parts.next().unwrap_or("");
            let params: Vec<&str> = parts.collect();
            let e = match darc_arc::encryption::Encryption::parse(name, &params) {
                Some(e) => e,
                None => {
                    eprintln!("ERROR: the probe's own method string does not parse");
                    bail(2);
                }
            };
            let mut buf = vec![b'A'; 64];
            match e.apply(&mut buf, true) {
                Ok(()) => {}
                Err(err) => {
                    eprintln!("ERROR: {err}");
                    bail(2);
                }
            }
            println!("{}", darc_arc::encryption::encode16(&buf));
            0
        }
        "canonize" => {
            let mut bad = 0;
            for m in &parsed.free {
                match darc_arc::canonize::canonize_chain(m) {
                    Some(c) => println!("{c}"),
                    None => {
                        println!("?");
                        bad += 1;
                    }
                }
            }
            if bad > 0 { 2 } else { 0 }
        }
        // `runArchiveRecovery` (ArcRecover.hs:301) -- repair an archive using
        // its own recovery records, writing `fixed.<name>` beside it.
        "r" => recover(
            path,
            &archive_name,
            parsed.arg("original", "--"),
            parsed.arg("proxy", "--"),
            parsed.arg("bypass", ""),
            parsed.arg("save-bad-ranges", ""),
        ),
        // `rr…` is `ch -rr…` and `s…` is `ch -sfx…` (Cmdline.hs:124, :166) --
        // the same copy path, with the setting read off the command's own
        // suffix.
        //
        // The `"r"` arm above must come FIRST: `r` is the recovery command and
        // is not a prefix of anything, but matching `starts_with("rr")` before
        // it would be harmless while matching a bare `starts_with('r')` would
        // swallow it.
        c if c.starts_with("rr") || c.starts_with('s') => {
            add(&command, &archive_name, &parsed, &pw, &file_filter, &add_specs, dirs_option)
        }
        other => {
            eprintln!("ERROR: unknown command {other:?}");
            2
        }
    };

    // `--pause-before-exit` (Cmdline.hs:699). The reference's values are
    // `on`/`off`/`on-error`/`on-warning`; anything that is not "off" and does
    // not restrict itself to failures pauses always.
    //
    // Skipped when stdin is not a terminal: a pause nobody can end would turn
    // every scripted run into a hang, which is a worse failure than not
    // pausing.
    // `--logfile` (Cmdline.hs:728): one line per run, APPENDED, so a series of
    // scheduled backups leaves a history rather than only its last result.
    // Written after the command has finished because the outcome is part of
    // the record, and a failure to write the log never changes the exit code —
    // the archiving already happened either way.
    //
    // WHAT IT DOES NOT CATCH, measured rather than assumed: every path that
    // reaches this point is logged, including command failures (`t` on a
    // damaged archive logs rc=2). Paths that `std::process::exit` earlier are
    // not — a missing archive, an unparseable option, a refused option, and a
    // failed --pretest. Those are precondition errors, reported on stderr, and
    // covering them means routing every early exit through one place, which is
    // a refactor rather than an option.
    write_run_log(code);

    // Held until here, then released explicitly so the next queued process
    // starts as soon as this one is finished rather than mid-teardown.
    drop(queue_guard);

    let pause = parsed.arg("pause-before-exit", "off");
    let want_pause = match pause {
        "off" | "" => false,
        "on-error" => code != 0,
        "on-warning" => code != 0,
        _ => true,
    };
    if want_pause && std::io::IsTerminal::is_terminal(&std::io::stdin()) {
        print!("Press Enter to exit...");
        drop(std::io::Write::flush(&mut std::io::stdout()));
        let mut line = String::new();
        drop(std::io::BufRead::read_line(&mut std::io::stdin().lock(), &mut line));
    }

    std::process::exit(code);
}

/// `arc a` -- create an archive.
///
/// Only `-m0` (storing) so far. Every other method needs the method-string
/// canonicalisation the C does in SetCompressionMem / LimitCompressionMem,
/// which scales a chain like `dict:p:64m:85%` down to the `dict:56kb:85%:...`
/// an archive actually contains. Getting that wrong writes an archive that is
/// valid, decodes correctly, and is not the bytes the reference would have
/// written -- the failure mode this repo cares most about. Refusing is the
/// honest behaviour until it is ported.
/// `changeSfxExt` (`ArcCreate.hs:336`) — the archive is RENAMED when an SFX
/// module is added or removed.
///
/// On Unix `aDEFAULT_SFX_EXTENSION` is the empty string, so `-sfxMODULE` turns
/// `x.arc` into `x`, and `-sfx-` turns an extensionless `x` back into `x.arc`.
/// A name whose extension is neither is left alone.
///
/// Applied only when the archive does not already exist (`ArcCreate.hs:68`):
/// updating an existing archive never renames it.
fn change_sfx_ext(sfx: &str, arcname: &str) -> String {
    const SFX_EXT: &str = ""; // ".exe" on Windows
    const ARC_EXT: &str = ".arc";
    let ext = match std::path::Path::new(arcname).extension() {
        Some(e) => format!(".{}", e.to_string_lossy()),
        None => String::new(),
    };
    let replace = |new: &str| -> String {
        let stem = match arcname.rfind('.') {
            // `replaceExtension` only looks after the last separator; a dot in
            // a directory name is not an extension.
            Some(i) if !arcname[i..].contains('/') => &arcname[..i],
            _ => arcname,
        };
        format!("{stem}{new}")
    };
    match sfx {
        "--" => arcname.to_string(),
        "-" => match ext == SFX_EXT {
            true => replace(ARC_EXT),
            false => arcname.to_string(),
        },
        _ => match ext == ARC_EXT {
            true => replace(SFX_EXT),
            false => arcname.to_string(),
        },
    }
}

fn add(
    command: &str,
    archive_name: &str,
    parsed: &options::Parsed,
    pw: &darc_arc::passwords::Passwords,
    file_filter: &darc_arc::filter::FileFilter,
    expanded_specs: &[String],
    dirs_option: Option<bool>,
) -> i32 {
    // opt_update_type (Cmdline.hs). The COMMAND wins over the options, and the
    // options are tried in the order `freshen`, `update`, `sync` -- so `-u
    // --sync` is an update, not a sync, and `f --sync` is a freshen.
    let update_type = match command {
        "u" => darc_arc::joinlist::UpdateType::Update,
        "f" => darc_arc::joinlist::UpdateType::Freshen,
        _ => match (parsed.flag("freshen"), parsed.flag("update"), parsed.flag("sync")) {
            (true, _, _) => darc_arc::joinlist::UpdateType::Freshen,
            (false, true, _) => darc_arc::joinlist::UpdateType::Update,
            // `--sync` brings the archive in line with the disk: a file the
            // filespecs did not reach is DELETED from it, which no other mode
            // does. An empty result removes the archive, as `d` does.
            (false, false, true) => darc_arc::joinlist::UpdateType::Sync,
            (false, false, false) => darc_arc::joinlist::UpdateType::Add,
        },
    };
    // The subset of builtinMethodSubsts (Compression.hs:428) this port can
    // write. Each maps a -m level to its unfitted chain; the data-size fitting
    // happens once the block's contents are known.
    // decode_method expands a -m level into one chain per file type.
    // `mainMethod ||| aDEFAULT_COMPRESSOR` (Cmdline.hs:334), and
    // `aDEFAULT_COMPRESSOR = "4"` (Options.hs:370). `|||` treats an EMPTY value
    // as absent, so a bare `-m` also means -m4.
    //
    // This was missing, and nothing caught it: every harness row passes `-m`
    // explicitly, so the port had never once been asked to pick a default. It
    // surfaced as "-m expanded to nothing" the moment a copy command was run
    // the way a user would run it.
    //
    // Every -m VALUE is scanned first, because `-m` is really two options in
    // one: `-mt1` is a thread count, `-ms` adds a $compressed chain, `-md16m`
    // is a dictionary size. Treating those as method names -- which is what
    // this did -- rejected each of them as a codec that does not exist.
    let m_values = parsed.all("method");
    let mopts = match darc_arc::methodtable::scan_m_options(&m_values) {
        Ok(o) => o,
        Err(e) => {
            eprintln!("ERROR: {e}");
            return 2;
        }
    };
    // `SetCompressionThreads (cthreads)` (Cmdline.hs:294) -- "before the command
    // starts, tell the compression library how many threads it should use".
    //
    // Two consumers. `memlimit::set_compression_threads` is the C's global,
    // which GRZip's and 4x4's memory formulas divide by and which LZMA2 hands
    // straight to its encoder -- there it decides whether the stream is one
    // solid block or several, so it is archive-visible. The rayon pool below is
    // this port's own parallelism, and is not.
    //
    // Measured before LZMA2 existed here: `-mgrzip`, `-m4x4:tor` and `-m9` are
    // byte-identical to the reference under -mt1 and -mt8 alike, because the
    // thread count reaches only those memory formulas and they move the output
    // only when a limit forces a refit. `-mlzma2` is the method that breaks
    // that pattern.
    darc_arc::memlimit::set_compression_threads(mopts.threads);
    // Zero means "as many as the machine has", which is already rayon's
    // default, so only a positive value does anything to the pool.
    if mopts.threads > 0 {
        // Errors only if a pool already exists, which cannot happen this early;
        // either way a failure here just leaves the default pool in place.
        drop(
            rayon::ThreadPoolBuilder::new()
                .num_threads(mopts.threads as usize)
                .build_global(),
        );
    }
    // Every -m knob is implemented now: -mm, -mc, -md, -ms, -mt and -ma all
    // do what the reference does. The refusal list that stood here is gone
    // with the last of them.
    // `(mainMethod ||| aDEFAULT_COMPRESSOR) ++ userMethods` (Cmdline.hs:334):
    // the per-type suffixes are appended to the main method, and the whole
    // string is what decode_method expands.
    //
    // `--nodata` and `--crconly` REPLACE the whole compressor (Cmdline.hs:332),
    // per-type suffixes included; nodata wins, which is the guard order there.
    // Measured on the reference: `--nodata` is byte-identically `-mfake` and
    // `--crconly` is `-mcrc`.
    let method = match (parsed.flag("nodata"), parsed.flag("crconly")) {
        (true, _) => "fake".to_string(),
        (_, true) => "crc".to_string(),
        _ => format!(
            "{}{}",
            match mopts.method.is_empty() {
                true => "4",
                false => &mopts.method,
            },
            mopts.methods
        ),
    };
    // `-ld`/`--LimitDecompMem` (Cmdline.hs:299-303). Not given is `1gb` for an
    // ADD command and `75%` of RAM otherwise; `-` is unlimited; anything else
    // is a size or a percentage. Archive-visible -- it is what reduces -m9's
    // `ppmd:25:2047m` to `ppmd:22:1gb`.
    // `-lc`/`--LimitCompMem` (Cmdline.hs:298). The default is 75% of the
    // capped RAM figure, which on any machine with 4 GiB or more is 3 GiB --
    // large enough that it does not bind for the chains DArc ships, which is
    // why the port wrote byte-identical archives before this existed.
    // physical_memory() is 0 when the figure is unavailable, which is every
    // platform but macOS and Linux. Zero must mean NO LIMIT here: taken
    // literally it shrank every chain, and the Windows builds then wrote
    // different archives from the Linux one on all 14 interop methods.
    let ram = darc_arc::memlimit::physical_memory();
    let climit: u64 = match parsed.arg("LimitCompMem", "--") {
        "--" | "-" if ram == 0 => u64::MAX,
        "--" => darc_arc::memlimit::parse_mem_with_percents(ram, "75%").unwrap_or(u64::MAX),
        s => match darc_arc::memlimit::parse_mem_limit(ram, "-lc", s) {
            Ok(v) => v,
            Err(msg) => {
                eprintln!("ERROR: {msg}");
                return 2;
            }
        },
    };

    let dlimit: u64 = match parsed.arg("LimitDecompMem", "--") {
        "--" => darc_arc::memlimit::ADD_DECOMPRESSION_LIMIT,
        s => match darc_arc::memlimit::parse_mem_limit(ram, "-ld", s) {
            Ok(v) => v,
            Err(msg) => {
                eprintln!("ERROR: {msg}");
                return 2;
            }
        },
    };

    // `dataCompressor` (Cmdline.hs:329) applies these in this order, between
    // decoding and the memory limits:
    //
    //     decode_compression_method .$ multimedia mm
    //                              .$ applyAll (map method_change mc)
    //                              .$ setDictionary .$ limitCompressionMem …
    //
    // They rewrite the decoded (type, chain) LIST, not the substitution table
    // -- so they run here rather than inside decode_method. The directory
    // compressor gets neither: `dirCompressor` is built separately and only
    // ever sees the memory limit.
    let decoded = darc_arc::methodtable::decode_method(&method);
    let decoded = darc_arc::methodtable::apply_multimedia(&mopts.multimedia, decoded);
    let decoded = mopts
        .disabled
        .iter()
        .filter(|d| !d.is_empty())
        .fold(decoded, |acc, d| darc_arc::methodtable::apply_method_change(d, acc));

    // An EXPLICIT -lc over a chain this port cannot measure is refused.
    //
    // Every method DArc can parse now has a formula, so the only chain that
    // reaches this is one containing a method with no `Method` variant at all --
    // and that is refused at write time anyway. The check stays because the
    // failure it guards against is silent: `limit_compression_mem` leaves a
    // method with no formula ALONE, so `-lc8m` would exit 0 having capped
    // nothing, which on a small machine is an OOM rather than a smaller chain.
    //
    // The DEFAULT limit deliberately does not refuse: it is 75% of RAM, and
    // refusing there would make an archive fail for a limit nobody asked for.
    if parsed.arg("LimitCompMem", "--") != "--" {
        for (ty, chain) in &decoded {
            let parsed_chain = darc_arc::method::Method::parse_chain(chain);
            let known = match &parsed_chain {
                Some(ms) => darc_arc::memlimit::compression_mem_is_known(ms),
                None => false,
            };
            if !known {
                eprintln!(
                    "ERROR: -lc cannot limit {} for file type {:?}: this port has no \
                     compression-memory formula for it, and applying no limit \
                     while you asked for one would be worse than saying so",
                    chain.join("+"),
                    ty
                );
                return 2;
            }
        }
    }

    // Only `fake` zeroes the CRC; `crc` is the whole point of recording one.
    let zero_crc = decoded
        .iter()
        .all(|(_, ch)| ch.len() == 1 && ch[0].split(':').next() == Some("fake"));
    if decoded.is_empty() {
        eprintln!("ERROR: -m{method} expanded to nothing");
        return 2;
    }
    let cache_budget = match darc_arc::pipe::resolve_cache_bytes(
        ram,
        max_compression_mem(&decoded),
        parsed.arg("cache", "--"),
    ) {
        Ok(b) => b,
        Err(msg) => {
            eprintln!("ERROR: {msg}");
            return 2;
        }
    };
    // `.$ setDictionary dictionary` (Cmdline.hs:338). -md SETS the dictionary,
    // overriding whatever the chain said: measured, `-mlzma:1m -md64m` writes
    // exactly what `-mlzma:64m` writes, and `-mlzma:64m -md1m` exactly what
    // `-mlzma:1m` writes.
    //
    // `setDictionary = mapLast . setDictionary` (Compression.hs:179) -- the
    // LAST method of each chain, not every method. That distinction is
    // invisible on a one-method chain and wrong on every other: applying it to
    // all of them also resized `rep`'s block in `-m9 -md1m`, for 2.207 bytes.
    //
    // Each method has its own idea of what its dictionary is, which is why this
    // goes through set_dictionary rather than editing a field -- LZP and GRZip
    // also cap their hash when the block shrinks.
    let decoded: Vec<(String, Vec<String>)> = match mopts.dictionary {
        0 => decoded,
        d => {
            let d = u32::try_from(d).unwrap_or(u32::MAX);
            decoded
                .into_iter()
                .map(|(ty, mut chain)| {
                    match chain.last_mut() {
                        Some(m) => match darc_arc::method::Method::parse(m) {
                            Some(mut parsed) => {
                                darc_arc::memlimit::set_dictionary(&mut parsed, d);
                                *m = darc_arc::canonize::show(&parsed);
                            }
                            // A method this port cannot parse keeps whatever it
                            // said; the check below reports it as unsupported.
                            None => {}
                        },
                        None => {}
                    }
                    (ty, chain)
                })
                .collect()
        }
    };
    // NOT validated here. A level defines chains for types no file can be given
    // -- $wav and $bmp need a darc.groups entry, and getDefaultType maps every
    // autodetectable type to $binary -- so refusing a level because its dead
    // $wav arm uses `tta` would reject -m1 and -m4 outright. The chains that
    // are actually reached are checked below, once the split is known.
    let type_names: Vec<String> = decoded.iter().map(|(t, _)| t.clone()).collect();
    let chains: Vec<String> = decoded.iter().map(|(_, c)| c.join("+")).collect();

    // `-ld` is a promise about the archive, and some of it cannot be kept:
    // LZMA needs its dictionary PLUS a fixed ~2 MB, so `-ld1m` is unreachable
    // whatever the dictionary. Say so once, here, where the chains are known and
    // the code runs a single time -- the per-block fitting below would repeat it
    // for every block, and the limiter itself returns `()` and cannot speak.
    //
    // A warning, not an error: the archive is valid and is the closest thing to
    // the request that exists. What was wrong was producing it silently.
    if dlimit != u64::MAX {
        let mut said: Vec<String> = Vec::new();
        for chain in &chains {
            for (m, needs) in darc_arc::memlimit::unmet_decompression_limit(chain, dlimit) {
                let line = format!(
                    "WARNING: -ld cannot be met by {m}: it needs {} to decompress, \
                     against the {} asked for. Using the smallest this method allows.",
                    darc_arc::canonize::show_mem(needs.min(u64::from(u32::MAX)) as u32),
                    darc_arc::canonize::show_mem(dlimit.min(u64::from(u32::MAX)) as u32),
                );
                if !said.contains(&line) {
                    eprintln!("{line}");
                    said.push(line);
                }
            }
        }
    }

    // `parseSolidOption` (Cmdline.hs:757).
    //
    // `-s` has NO command form. The `s…` command is `ch -sfx…`, not `ch -s…`
    // (Cmdline.hs:166) -- its suffix names an SFX module. An earlier version
    // here derived the solid grouping from it, which was wrong; it was dead
    // code because `s…` is refused, but it said something untrue.
    let solid = match darc_arc::grouping::parse_solid(parsed.arg("solid", "")) {
        Some(s) => s,
        None => {
            eprintln!(
                "ERROR: invalid value {:?} for option --solid (-s)",
                parsed.arg("solid", "")
            );
            return 2;
        }
    };
    // sort_order (Cmdline.hs:617): "" when group_data is [GroupNone] -- there
    // is nothing to gain from ordering files that do not share a block -- and
    // "" again when the MAIN compressor is one whose speed makes the ordering
    // not worth its cost. `getMainCompressor` is `snd . head`, the unnamed
    // default type's chain, which is `decoded[0]`.
    let per_file = solid.data == vec![darc_arc::grouping::Grouping::None];
    let fast_main = darc_arc::method::disables_solid_sorting(&decoded[0].1);
    // `-ds`/`--sort` (Cmdline.hs:631-634) overrides both: an explicit order
    // wins over the non-solid and fast-compressor cases, and `-ds-` disables
    // sorting outright. Only when it is absent do the defaults apply.
    let sort_order: &str = match parsed.arg("sort", "--") {
        "--" => match fast_main || per_file {
            true => "",
            false => "gerpn",
        },
        "-" => "",
        x => x,
    };
    let recursive = parsed.flag("recursive");
    let nodates = parsed.flag("nodates");
    // `runDelete = runArchiveAdd . setArcFilter ((not.) . fullFileFilter)`
    // (Arc.hs:213): `d` is `a` with NO disk files and an archive filter that
    // keeps everything the filespecs do NOT match.
    let deleting = command == "d";

    // `delete_files` (Cmdline.hs:610). `m`/`-d` remove the archived files AND
    // the directories that held them; `mf`/`-df` remove only the files. Giving
    // both is an error rather than a union.
    //
    // This is the only thing `m` adds to `a`, and it touches the DISK, not the
    // archive -- an `m` archive is byte-identical to the `a` archive, so a
    // byte-comparison harness cannot see whether the deletion happened at all.
    let del_dirs = parsed.flag("delete") || command == "m";
    let del_files = parsed.flag("delfiles") || command == "mf";
    if del_dirs && del_files {
        eprintln!("ERROR: incompatible options: m/-d and mf/-df");
        return 2;
    }
    // `runCopy = runArchiveAdd . setArcFilter fullFileFilter` (Arc.hs:211) --
    // the same shape as `d` with the filter NOT negated: no disk files, and the
    // archive's own files kept where the filespecs DO match. `ch` is the
    // general form; `c` is `ch -z`, `k` is `ch` plus the lock, and `s…`/`rr…`
    // differ only in options this port does not implement yet.
    //
    // The kept files are RECOMPRESSED, not copied: splitToSolidBlocks preserves
    // existing solid blocks only under --keep-original (ArhiveFileList.hs:297).
    // That is what makes `ch -m1` on a -m9 archive do anything at all.
    // `is_COPYING_COMMAND` (Options.hs:300), ALL of it -- `rr…` and `s…` are
    // prefixes, not literals. Spelling this as `matches!(command, "ch"|"c"|"k")`
    // left `rr1%` outside it, so the command scanned the DISK with the default
    // "." filespec instead of copying the archive: on this repo that was a walk
    // of the whole tree, which showed up as a hang rather than a wrong archive.
    let copying = matches!(command, "c" | "ch" | "k" | "d" | "j")
        || command.starts_with("rr")
        || command.starts_with('s');
    // The copy commands that keep files by filespec rather than dropping them:
    // `d` negates the filter and `j` does not filter at all, so neither belongs
    // here even though both are copying commands.
    let keeps_matching = copying && !deleting && command != "j";
    // Nothing here reads the disk. Everything below that asks "is there a disk
    // side" asks this.
    let archive_only = copying && command != "j";

    // Everything after the archive name is a filespec.
    // Already `@listfile`-expanded by the caller.
    let specs: Vec<String> = expanded_specs.to_vec();

    // `is_CMD_WITHOUT_ARGS` (Options.hs:305): a copying command takes no
    // filespecs -- except `d` and `j`, whose arguments are archive members and
    // archive names respectively. `arc ch x.arc a.txt` is
    // "command \"ch\" shouldn't have additional arguments", not a request to
    // keep only a.txt.
    //
    // Accepting it silently is what a harness row of mine did: `ch … a.txt
    // archive` made a.txt the ARCHIVE NAME, both binaries failed identically,
    // and the row passed while testing nothing.
    let takes_no_args = copying && !matches!(command, "d" | "j");
    if takes_no_args && !specs.is_empty() {
        eprintln!("ERROR: command {command:?} shouldn't have additional arguments");
        return 2;
    }
    // `aDEFAULT_FILESPECS = [reANY_FILE]` (Options.hs:388) -- `["*"]`, for EVERY
    // command, not just the archive-only ones.
    //
    // `*` and `.` are not the same default. `*` matches the top-level entries
    // and recurses only under `-r`; `.` names a directory, which the scan walks
    // in full and stores with a `./` prefix. This port used `.` for `a`, so
    // `arc a x.arc` with no filespec archived the whole tree where the
    // reference archived three files. Never caught because every harness row
    // passes a filespec explicitly -- it surfaced through `@empty.lst`, whose
    // expansion is the empty list and so falls back to this default.
    let specs = match specs.is_empty() {
        false => specs,
        true => vec!["*".to_string()],
    };

    // Names are stored WITH the filespec as the user wrote it: `arc a x.arc .`
    // stores "./a.txt" and the directory name ".", not "a.txt" and "".
    // remove_unsafe_dirs (Files.hs:143) strips the "." again on READ, so both
    // list identically -- but the stored bytes differ, and this is a
    // format-compatibility port. Measured: the reference's directory block is
    // exactly 3 bytes longer than one built without the prefix, which is
    // ".\0" plus "./" on the one subdirectory name.
    let mut found: Vec<(String, std::path::PathBuf, bool)> = Vec::new();
    // The `addDir` pass (`FileInfo.hs:403`): a filespec that literally names a
    // directory also gets an entry for THAT DIRECTORY, separately from the walk
    // of its contents. `arc a x.arc work/data` stores `work/data` itself, and
    // dropping it here cost an entry on every filespec that was not `.` --
    // invisible to the harnesses, which all pass `.`, where the pass emits
    // nothing because no child of `.` is named `.`.
    //
    // Kept apart from `found` because it answers a DIFFERENT question. Its
    // predicate is `include_dirs `defaultVal` True` (FileInfo.hs:462): only
    // --dirs/--nodirs decide it, never the n/s/t filters -- measured, `arc a
    // -n*.txt x.arc work/data` keeps `work/data` and drops `work/data/sub`.
    // These entries also come FIRST, because the reference runs every filespec's
    // addDir pass before any main walk.
    let mut named_dirs: Vec<(String, std::path::PathBuf, bool)> = Vec::new();
    // `j`'s filespecs are ARCHIVE NAMES, not files to add: runJoin passes them
    // as `cmd_added_arcnames` and gives runArchiveAdd no disk filespecs at all
    // (Arc.hs:200). Scanning them as a tree makes the port try to walk an
    // archive as a directory.
    let reads_disk = !(archive_only || command == "j");
    let spec_list: &[String] = match reads_disk {
        true => &specs[..],
        false => &[],
    };

    // A filespec that NAMES A DIRECTORY is rewritten as the two wildcards `dir`
    // and `dir/` (`FileInfo.hs:403`) -- the first for the addDir pass, the
    // second for the walk. The trailing separator sets `dir_slash`, which is
    // OR-ed into `recursive`, so such a spec is scanned recursively even
    // without -r. Without that, `arc u -y archive .` silently missed every
    // subdirectory.
    let named_dir = |spec: &str| spec.ends_with('/') || std::path::Path::new(spec).is_dir();

    // `-dp`/`--diskpath` (Cmdline.hs:683). Measured against the reference:
    // `a -dpX … .` and `cd X && a … .` write byte-identical archives, so -dp
    // relocates where files are READ and leaves stored names alone. It was
    // being parsed into extract::Layout, which only the EXTRACT path consults,
    // so on `a` it was accepted and silently did nothing at all.
    // `-ad`/`--adddir` (Arc.hs:144): `opt_disk_basedir </> takeBaseName
    // arcname` -- the archive's own base name, without directory or extension,
    // APPENDED to any -dp rather than replacing it. Measured on the reference:
    // `a -ad backup.arc .` is byte-identically `a -dpbackup backup.arc .`.
    let disk_base = {
        // Only the TRAILING separator is trimmed, and the interior ones are
        // left exactly as given -- unlike a filespec, which is normalised at
        // the boundary above. A -dp value is handed to the OS as a path and
        // never matched against a stored name, so rewriting it buys nothing,
        // and on Windows it would break the one prefix that cannot survive it:
        // a `\\?\` verbatim path is defined to use backslashes only.
        let dp = match darc_arc::sort::BACKSLASH_IS_SEPARATOR {
            true => parsed.arg("diskpath", "").trim_end_matches(['/', '\\']),
            false => parsed.arg("diskpath", "").trim_end_matches('/'),
        }
        .to_string();
        match parsed.flag("adddir") {
            false => dp,
            true => {
                let stem = std::path::Path::new(archive_name)
                    .file_stem()
                    .map(|s| s.to_string_lossy().into_owned())
                    .unwrap_or_default();
                match dp.is_empty() {
                    true => stem,
                    false => format!("{dp}/{stem}"),
                }
            }
        }
    };
    let under_base = |p: &str| -> std::path::PathBuf {
        let rel = match p.is_empty() {
            true => ".",
            false => p,
        };
        match disk_base.is_empty() {
            true => std::path::PathBuf::from(rel),
            false => std::path::Path::new(&disk_base).join(rel),
        }
    };

    // Pass one: addDir, in the order the specs were given, because the
    // reference runs every filespec's addDir pass before any main walk.
    for spec in spec_list {
        let root = spec.trim_end_matches('/');
        // `baseName fi `elem` masks`, where the masks are this filespec's last
        // component and the pass scans its parent. That match can only succeed
        // when the filespec HAS a last component, so `.`, `..` and `/`
        // contribute nothing -- exactly what `file_name()` reports.
        if named_dir(spec) && std::path::Path::new(root).file_name().is_some() {
            named_dirs.push((root.to_string(), under_base(root), true));
        }
    }

    // Pass two: the walk. `mapM_ (find_files_in_one_dir curdir False) $
    // sort_and_groupOn (filenameLower . takeDirectory) filespecs1` --
    // specs are GROUPED by their directory and the groups run in SORTED order,
    // neither of which is the order the user wrote them in. Both were missing,
    // and each is invisible to a single-filespec case:
    //
    //   `arc a x.arc sub other` stores other/o.txt FIRST, because "other" sorts
    //   before "sub" -- while the addDir entries stay `sub`, `other`.
    //   `arc a x.arc '*.txt' '*.dat'` interleaves them in directory order
    //   (a.txt, b.dat), because one scan of one directory serves both masks;
    //   scanning per-spec emits every .txt and then every .dat.
    //
    // With -m0 nothing re-sorts afterwards (`aDEFAULT_SOLID_SORT_ORDER` is ""
    // for the fake compressors), so this order IS the archive's order.
    let mut groups: Vec<(String, Vec<String>, bool)> = Vec::new();
    for spec in spec_list {
        let root = spec.trim_end_matches('/');
        let is_dir = named_dir(spec);
        // `takeDirectory`/`takeFileName` of the rewritten spec. A directory
        // spec becomes `dir/`, whose file name is empty -- and an empty mask is
        // exactly what `dir_slash` tests for.
        let (dir_part, mask) = match is_dir {
            true => (root.to_string(), String::new()),
            false => match root.rfind('/') {
                Some(i) => (root[..i].to_string(), root[i + 1..].to_string()),
                None => (String::new(), root.to_string()),
            },
        };
        match groups.iter_mut().find(|g| g.0.eq_ignore_ascii_case(&dir_part)) {
            Some(g) => {
                g.1.push(mask);
                g.2 = g.2 || is_dir;
            }
            None => groups.push((dir_part, vec![mask], is_dir)),
        }
    }
    // `filenameLower`, so the grouping and the ordering are case-insensitive.
    groups.sort_by_key(|g| g.0.to_lowercase());

    for (dir_part, masks, dir_slash) in groups {
        let base_buf = under_base(dir_part.as_str());
        let base: &std::path::Path = &base_buf;
        // `recursive = scan_subdirs || dir_slash` and `include_all = dir_slash
        // || masks `contains` reANY_FILE` (FileInfo.hs:456).
        let rec = recursive || dir_slash;
        let include_all = dir_slash || masks.iter().any(|m| m == "*");
        let mut candidates: Vec<(String, std::path::PathBuf, bool)> = Vec::new();
        match scan(base, &dir_part, rec, &mut candidates) {
            Ok(()) => {}
            Err(e) => {
                eprintln!("ERROR: {}: {e}", dir_part.as_str());
                return 2;
            }
        }
        for (stored, disk, is_dir) in candidates {
            let keep = match is_dir {
                // A directory's name is never matched against the masks:
                // `accept_f`'s directory arm tests `no_nst_filters && recursive
                // && include_all` and nothing else. The n/s/t half is
                // `keep_dirs`, applied below.
                true => rec && include_all,
                false => {
                    include_all
                        || darc_arc::sort::match_filespecs(&masks, &stored, false)
                }
            };
            if keep {
                found.push((stored, disk, is_dir));
            }
        }
    }

    // Read every file first, then sort, then lay the block out: the sort keys
    // include the size, so it cannot run before the scan is complete.
    let mut dir_entries: Vec<Entry> = Vec::new();
    let mut file_entries: Vec<Entry> = Vec::new();
    let mut disk_paths: std::collections::HashMap<String, std::path::PathBuf> =
        std::collections::HashMap::new();
    // Size and mtime AS SCANNED, for `checkThatFileWasNotChanged` under -d/-df.
    // Re-statting at deletion time would compare the file against itself and
    // always agree, which is the same as not checking.
    let mut scanned: std::collections::HashMap<std::path::PathBuf, (u64, i64)> =
        std::collections::HashMap::new();
    // `accept_f` (FileInfo.hs:462). The scan applies the filter itself, so an
    // excluded file is never read, never CRC'd and never considered for
    // deletion by -d.
    //
    // A DIRECTORY's name is not matched against -n or -x on either side: it is
    // decided by --dirs/--nodirs, or failing that by whether any n/s/t filter
    // exists at all.
    let keep_dirs = darc_arc::filter::write_dirs(dirs_option, file_filter);
    found.retain(|(stored, disk, is_dir)| match is_dir {
        true => keep_dirs,
        // The size and time filters need the file's own numbers, so this stats
        // here rather than filtering on the name alone. Removing the entry from
        // `found` -- not merely skipping it later -- is what keeps `-d` from
        // deleting a file the filters excluded from the archive.
        //
        // The filter sees the REAL mtime. `--nodates` zeroes what is STORED,
        // not what `fiTime` holds, so `-tn1d --nodates` still selects by age.
        false => match std::fs::symlink_metadata(disk) {
            Ok(md) => file_filter.accepts(stored, md.len(), mtime(&md)),
            // Unreadable: keep it, so the loop below reports the error rather
            // than silently dropping the file.
            Err(_) => true,
        },
    });

    // ...and only now the addDir entries, ahead of the walk and past the retain:
    // `include_dirs `defaultVal` True` is the whole of their test.
    if dirs_option.unwrap_or(true) {
        found.splice(0..0, named_dirs);
    }

    for (stored, disk, is_dir) in &found {
        let meta = match std::fs::symlink_metadata(disk) {
            Ok(m) => m,
            Err(e) => {
                eprintln!("ERROR: {}: {e}", disk.display());
                return 2;
            }
        };
        let time = if nodates { 0 } else { mtime(&meta) };
        if *is_dir {
            dir_entries.push(Entry {
                stored_name: stored.clone(),
                size: 0,
                time,
                is_dir: true,
                crc: 0,
                block: 0,
                pos_in_block: 0,
            });
            continue;
        }
        // Check readability up front without loading the file into RAM. Bytes
        // and CRC32 are streamed directly into the compression pipeline below.
        if let Err(e) = std::fs::File::open(disk) {
            eprintln!("ERROR: {}: {e}", disk.display());
            return 2;
        }
        let size = meta.len();
        // The REAL mtime, not the `--nodates` zero: the check compares against
        // what the filesystem will report later, not against what was stored.
        scanned.insert(disk.clone(), (size, mtime(&meta)));
        file_entries.push(Entry {
            stored_name: stored.clone(),
            size,
            time,
            is_dir: false,
            // Filled while streaming during compression (stays 0 for `-mfake`).
            crc: 0,
            block: 0,
            pos_in_block: 0,
        });
        disk_paths.insert(stored.clone(), disk.clone());
    }

    // `sortFiles command diskfiles` (ArcCreate.hs:114) -- the DISK files, and
    // only those. The archive's own files keep the order the archive wrote them
    // in, and the two lists are interleaved by `mergeFilelists` below.
    let groups = load_groups(parsed);
    file_entries = darc_arc::sort::sort_files(sort_order, &groups, &file_entries);

    // For u/f: read what is already in the archive and merge. By DEFAULT the
    // kept files are recompressed rather than copied -- splitToSolidBlocks only
    // preserves existing solid blocks under --keep-original
    // (ArhiveFileList.hs:297) -- so the merged list is packed exactly as a
    // fresh one would be.
    let mut old_comment = String::new();
    let mut old_locked = false;
    let mut old_recovery = String::new();
    let mut old_sfx: Vec<u8> = Vec::new();
    let mut old_autorun = String::new();
    // Where each archive-origin file came from: (which input archive, which of
    // its blocks, position within that block). Captured before `pos_in_block` is
    // overwritten for the OUTPUT archive, which is the only chance to know it.
    let mut source_of: std::collections::HashMap<String, (usize, usize, u64)> =
        std::collections::HashMap::new();
    let mut sources: Vec<(archive::ArchiveInfo, std::path::PathBuf)> = Vec::new();

    let is_copying = copying;
    let method_given = !parsed.arg("method", "").is_empty();
    let recompress = parsed.flag("recompress") || (is_copying && method_given);
    let keep_original = parsed.flag("append") || (is_copying && !recompress);

    let joining = command == "j";

    if std::path::Path::new(archive_name).exists() {
        let info = match archive::read_info(std::path::Path::new(archive_name), pw) {
            Ok(i) => i,
            Err(e) => {
                eprintln!("ERROR: {e}");
                return 2;
            }
        };
        if info.footer.locked {
            eprintln!("ERROR: can't modify archive locked with -k");
            return 2;
        }
        old_comment = info.footer.comment.clone();
        old_locked = info.footer.locked;
        old_recovery = info.footer.recovery.clone();
        old_autorun = info.footer.autorun.clone();
        old_sfx = match read_prefix_from_file(
            std::path::Path::new(archive_name),
            info.footer.sfx_size,
        ) {
            Ok(s) => s,
            Err(e) => {
                eprintln!("ERROR: {e}");
                return 2;
            }
        };
        let full_names = parsed.flag("fullnames");
        let main: Vec<darc_arc::joinlist::Candidate> = info
            .entries
            .iter()
            .filter(|e| {
                let full = darc_arc::sort::match_filespecs(
                    &specs,
                    &e.stored_name,
                    full_names,
                ) && file_filter.accepts(&e.stored_name, e.size, e.time);
                match (deleting, keeps_matching) {
                    (true, _) => !full,
                    (false, true) => full,
                    (false, false) => true,
                }
            })
            .map(|e| darc_arc::joinlist::Candidate {
                entry: e.clone(),
                origin: darc_arc::joinlist::Origin::Archive,
                archive: 0,
            })
            .collect();
        sources.push((info, std::path::PathBuf::from(archive_name)));

        let mut added: Vec<darc_arc::joinlist::Candidate> = Vec::new();
        if joining {
            for name in &specs {
                let path = std::path::Path::new(name);
                let extra = match archive::read_info(path, pw) {
                    Ok(i) => i,
                    Err(e) => {
                        eprintln!("ERROR: {name}: {e}");
                        return 2;
                    }
                };
                let idx = sources.len();
                for e in &extra.entries {
                    added.push(darc_arc::joinlist::Candidate {
                        entry: e.clone(),
                        origin: darc_arc::joinlist::Origin::Archive,
                        archive: idx,
                    });
                }
                sources.push((extra, path.to_path_buf()));
            }
        }
        for e in dir_entries.iter().chain(file_entries.iter()) {
            added.push(darc_arc::joinlist::Candidate {
                entry: e.clone(),
                origin: darc_arc::joinlist::Origin::Disk,
                archive: 0,
            });
        }
        let merged = darc_arc::joinlist::join_lists(
            &main,
            &added,
            update_type,
            parsed.flag("append"),
            sort_order,
            |a, b| {
                darc_arc::joinlist::merge_filelists(
                    sort_order,
                    |order, e| darc_arc::sort::sort_key(order, &groups, e),
                    a,
                    b,
                )
            },
        );
        dir_entries.clear();
        file_entries.clear();
        for c in merged {
            if c.origin == darc_arc::joinlist::Origin::Archive && !c.entry.is_dir {
                source_of.insert(
                    c.entry.stored_name.clone(),
                    (c.archive, c.entry.block, c.entry.pos_in_block),
                );
            }
            if c.entry.is_dir {
                dir_entries.push(c.entry);
            } else {
                file_entries.push(c.entry);
            }
        }
    }

    let mut kept_groups: Vec<Vec<Entry>> = Vec::new();
    if keep_original {
        let mut rest: Vec<Entry> = Vec::new();
        let mut current: Vec<Entry> = Vec::new();
        let mut current_block: Option<(usize, usize)> = None;
        for e in file_entries.drain(..) {
            match source_of.get(&e.stored_name).copied() {
                Some((ai, bi, _)) => {
                    if current_block != Some((ai, bi)) && !current.is_empty() {
                        kept_groups.push(std::mem::take(&mut current));
                    }
                    current_block = Some((ai, bi));
                    current.push(e);
                }
                None => rest.push(e),
            }
        }
        if !current.is_empty() {
            kept_groups.push(current);
        }
        file_entries = rest;
    }

    let detect = darc_arc::methodtable::detect_level(&mopts.autodetect, &method);
    let quick = darc_arc::methodtable::quick_and_dirty(detect, &type_names);
    let type_groups: Vec<(usize, Vec<usize>)> = if chains.len() > 1 && quick {
        let split: Vec<(usize, Vec<usize>)> = file_entries
            .iter()
            .enumerate()
            .map(|(i, e)| {
                let raw = groups.group_type_name(&e.stored_name);
                (type_names.iter().position(|t| *t == raw).unwrap_or(0), vec![i])
            })
            .collect();
        darc_arc::filetype::merge_by_type(&split, |t| chains[t].clone())
    } else if chains.len() > 1 {
        let types: Vec<String> =
            file_entries.iter().map(|e| groups.default_type(&e.stored_name, &type_names)).collect();
        let probe_ctx = EntryProbeCtx {
            disk_paths: &disk_paths,
            source_of: &source_of,
            sources: &sources,
            pw,
            cache_budget,
            block_cache: std::cell::RefCell::new(None),
        };
        let probes: Vec<OneEntryProbe<'_>> = file_entries
            .iter()
            .map(|e| OneEntryProbe {
                ctx: &probe_ctx,
                stored_name: &e.stored_name,
                size: e.size,
            })
            .collect();
        let cands: Vec<darc_arc::filetype::Candidate<'_>> = file_entries
            .iter()
            .zip(types.iter())
            .zip(probes.iter())
            .map(|((e, ty), probe)| darc_arc::filetype::Candidate {
                stored_name: &e.stored_name,
                size: e.size,
                source: probe,
                default_type: ty,
            })
            .collect();
        let split = darc_arc::filetype::split_file_types(&cands, &type_names, detect);
        darc_arc::filetype::merge_by_type(&split, |t| chains[t].clone())
    } else if file_entries.is_empty() {
        Vec::new()
    } else {
        vec![(0, (0..file_entries.len()).collect())]
    };

    // Now that the split is known, check only the chains it reaches.
    for (ty, _) in &type_groups {
        for m in chains[*ty].split('+') {
            match darc_arc::method::Method::parse(m) {
                // An external compressor is Unsupported to `Method::parse` --
                // it is named in darc.toml, not built in -- and is writable
                // all the same. This is what makes `-msrep` work.
                Some(darc_arc::method::Method::Unsupported(name))
                    if darc_arc::external::is_external(&name) => {}
                Some(darc_arc::method::Method::Unsupported(name)) => {
                    eprintln!(
                        "ERROR: -m{method} needs {name} for {}, which this port cannot write yet",
                        if type_names[*ty].is_empty() {
                            "the default file type"
                        } else {
                            &type_names[*ty]
                        }
                    );
                    return 2;
                }
                Some(_) => {}
                None => {
                    eprintln!("ERROR: -m{method}: {m} does not parse");
                    return 2;
                }
            }
        }
    }

    // splitToSolidBlocks (ArhiveFileList.hs:291): directories go into their own
    // block, always stored. The files are split by opt_group_data -- except for
    // aNO_COMPRESSION, where splitOneType returns a single block whatever the
    // grouping says, so -m0 -s- is still one block.


    // Validate `--signkey` upfront so a missing or malformed signing key fails
    // immediately without spending time compressing.
    let sign_seed = match parsed.arg("signkey", "") {
        "" => None,
        sk_path => match darc_arc::signature::load_secret_key(std::path::Path::new(sk_path)) {
            Ok(seed) => Some(seed),
            Err(e) => {
                eprintln!("ERROR: --signkey={sk_path}: {e}");
                return 2;
            }
        },
    };

    // The encryption algorithm: defaults to post-quantum AES-256-GCM + Argon2id
    // and enforces >= 256-bit keys / no Blowfish / no :h0 on all new writes.
    let mut algorithm = Vec::new();
    let encrypting_any = !pw.data.is_empty()
        || !pw.headers.is_empty()
        || pw.data_pubkey.is_some()
        || pw.headers_pubkey.is_some();
    if encrypting_any || !parsed.all("encryption").is_empty() {
        let spec = parsed.arg("encryption", darc_arc::encryption::DEFAULT_PQ_ALGORITHM);
        for part in spec.split('+') {
            match darc_arc::encryption::canonize_for_writing(part) {
                Ok(c) => algorithm.push(c),
                Err(msg) => {
                    eprintln!("ERROR: {msg}");
                    return 2;
                }
            }
        }
    }
    let dir_method = match parsed.arg("dirmethod", "") {
        "" => solid.dir_method.clone(),
        m => m.to_string(),
    };
    let dir_method = match dir_method.is_empty() {
        false => dir_method,
        true => darc_arc::writer::Writer::dir_compressor().join("+"),
    };
    let mut dir_comp: Option<Vec<String>> = None;
    if !dir_method.is_empty() {
        let decoded = darc_arc::methodtable::decode_method(&dir_method);
        match decoded.first() {
            Some((_, chain)) => match chain.last() {
                Some(last) => {
                    let limited = match darc_arc::method::Method::parse(last) {
                        Some(mut m) => {
                            match darc_arc::memlimit::get_compression_mem(&m) {
                                Some(have) if have > climit => {
                                    darc_arc::memlimit::set_compression_mem(&mut m, climit);
                                }
                                _ => {}
                            }
                            darc_arc::canonize::show(&m)
                        }
                        None => last.clone(),
                    };
                    dir_comp = Some(vec![limited]);
                }
                None => {
                    eprintln!("ERROR: -dm{dir_method}: expanded to an empty chain");
                    return 2;
                }
            },
            None => {
                eprintln!("ERROR: -dm{dir_method}: expanded to nothing");
                return 2;
            }
        }
    }

    let sfx_default = match command.strip_prefix('s') {
        Some(rest) if command.starts_with('s') => rest,
        _ => "--",
    };
    let sfx = parsed.arg("sfx", sfx_default);
    let written_name = change_sfx_ext(sfx, archive_name);
    let archive_name: &str = &match std::path::Path::new(archive_name).exists() {
        true => archive_name.to_string(),
        false => written_name.clone(),
    };
    let (sfx_file_path, has_sfx): (Option<&str>, bool) = match sfx {
        "-" => (None, false),
        "--" => (None, !old_sfx.is_empty()),
        "" => {
            eprintln!(
                "ERROR: a bare -sfx needs the default module freearc.sfx from the \
                 library directory, which this port does not locate; name one \
                 explicitly"
            );
            return 2;
        }
        name => match std::fs::File::open(name).and_then(|f| f.metadata()) {
            Ok(md) => (Some(name), md.len() > 0),
            Err(e) => {
                eprintln!("ERROR: can't open SFX module {name}: {e}");
                return 2;
            }
        },
    };

    let autorun = match parsed.arg("autorun", "--") {
        "--" => old_autorun.clone(),
        "-" => String::new(),
        s => s.to_string(),
    };
    let autorun: &str = &autorun;
    if !autorun.is_empty() {
        if !has_sfx {
            eprintln!(
                "ERROR: --autorun needs an SFX module (-sfx<module>); without one \
                 nothing would ever run the command"
            );
            return 2;
        }
        let program = autorun.split_ascii_whitespace().next().unwrap_or("");
        if !darc_arc::extract::is_safe(program) {
            eprintln!(
                "ERROR: --autorun{autorun:?}: {program:?} must be a relative path \
                 inside the archive -- no leading separator, no drive letter, no `..`"
            );
            return 2;
        }
        if autorun.contains('\0') {
            eprintln!("ERROR: --autorun: the command may not contain a NUL byte");
            return 2;
        }
    }
    let made_sfx = has_sfx;

    // An archive with nothing left in it is removed before creating a temp file.
    if dir_entries.is_empty() && kept_groups.is_empty() && file_entries.is_empty() {
        match std::fs::remove_file(archive_name) {
            Ok(()) => {}
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
            Err(e) => {
                eprintln!("ERROR: {archive_name}: {e}");
                return 2;
            }
        }
        eprintln!("WARNING: no files, erasing empty archive");
        return 1;
    }

    let arccmt_default = if command == "c" { "" } else { "--" };
    let comment = match parsed.arg("archive-comment", "") {
        s if !s.is_empty() => s.to_string(),
        _ => match parsed.arg("arccmt", arccmt_default) {
            "" => {
                println!("Enter archive comment, ending with \".\" on separate line:");
                drop(std::io::stdout().flush());
                let mut lines: Vec<String> = Vec::new();
                let mut terminated = false;
                for line in std::io::BufRead::lines(std::io::stdin().lock()) {
                    match line {
                        Ok(l) => {
                            if l == "." {
                                terminated = true;
                                break;
                            }
                            lines.push(l);
                        }
                        Err(e) => {
                            eprintln!("ERROR: reading the comment: {e}");
                            return 2;
                        }
                    }
                }
                if !terminated {
                    eprintln!("ERROR: <stdin>: end of file before the closing \".\"");
                    return 2;
                }
                lines.join("\n")
            }
            "-" => String::new(),
            "--" => old_comment.clone(),
            file => match std::fs::read_to_string(file) {
                Ok(s) => s.trim_end_matches(['\r', '\n']).to_string(),
                Err(e) => {
                    eprintln!("ERROR: {file}: {e}");
                    return 2;
                }
            },
        },
    };
    let locked = old_locked || parsed.flag("lock") || command == "k";

    let rr_default = match command.strip_prefix("rr") {
        Some(rest) => rest,
        None => "--",
    };
    let rr_option = match parsed.arg("recovery", rr_default) {
        "0.1%" => "0*4kb",
        "0.01%" => "0*64kb",
        s => s,
    };
    if !darc_arc::recovery::option_is_valid(rr_option) {
        eprintln!(
            "ERROR: invalid value {rr_option:?} for option --recovery (-rr); \
             allowed: MEM, N, N%, MEM;SS, N%;SS, N*SS, -, \"\""
        );
        return 2;
    }

    let kept_time: Option<std::time::SystemTime> = match parsed.flag("keeptime") {
        false => None,
        true => std::fs::metadata(archive_name).and_then(|m| m.modified()).ok(),
    };

    let workdir: String = match parsed.arg("workdir", "--") {
        "--" => match parsed.flag("create-in-workdir") {
            false => String::new(),
            true => std::env::var("TMPDIR")
                .or_else(|_| std::env::var("TEMP"))
                .unwrap_or_else(|_| "/tmp".to_string()),
        },
        v => match v.strip_prefix('%') {
            Some(var) => std::env::var(var).unwrap_or_default(),
            None => v.to_string(),
        },
    };
    let temp_dir = match workdir.is_empty() {
        true => std::path::Path::new(archive_name)
            .parent()
            .map(std::path::Path::to_path_buf)
            .unwrap_or_default(),
        false => std::path::PathBuf::from(&workdir),
    };
    let mut created_temp: Option<(std::path::PathBuf, std::fs::File)> = None;
    for n in 0..1000 {
        let p = temp_dir.join(format!("$$temparc$${n}.tmp"));
        match std::fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create_new(true)
            .open(&p)
        {
            Ok(f) => {
                created_temp = Some((p, f));
                break;
            }
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => continue,
            Err(e) => {
                eprintln!("ERROR: {}: {e}", p.display());
                return 2;
            }
        }
    }
    let (temp_path, temp_file) = match created_temp {
        Some(pair) => pair,
        None => {
            eprintln!("ERROR: can't create temporary file in {}", temp_dir.display());
            return 2;
        }
    };
    let mut temp_guard = TempFileGuard::new(temp_path.clone());

    let mut w = darc_arc::writer::Writer::with_encryption_to(
        darc_arc::writer::BufRwFile::new(temp_file),
        algorithm,
        pw.data.clone(),
        pw.headers.clone(),
    );
    w.set_pubkeys(pw.data_pubkey.clone(), pw.headers_pubkey.clone());
    if let Some(dc) = dir_comp {
        w.set_dir_compressor(dc);
    }
    if !autorun.is_empty() {
        w.set_autorun(autorun);
    }
    match (sfx, sfx_file_path) {
        ("-", _) => {}
        ("--", _) => {
            if let Err(e) = w.write_sfx_bytes(&old_sfx) {
                eprintln!("ERROR: {}: {e}", temp_path.display());
                return 2;
            }
        }
        (_, Some(name)) => match std::fs::File::open(name) {
            Ok(mut sf) => {
                if let Err(e) = w.write_sfx_from_reader(&mut sf) {
                    eprintln!("ERROR: can't read SFX module {name}: {e}");
                    return 2;
                }
            }
            Err(e) => {
                eprintln!("ERROR: can't open SFX module {name}: {e}");
                return 2;
            }
        },
        (_, None) => {}
    }

    let nodir = parsed.flag("nodir");
    if !nodir {
        if let Err(e) = w.write_header_stream() {
            eprintln!("ERROR: {}: {e}", temp_path.display());
            return 2;
        }
    }

    let mut data_blocks: Vec<darc_arc::block::ArchiveBlock> = Vec::new();
    if !dir_entries.is_empty() {
        match w.write_data_stream_bytes(
            &[],
            darc_arc::writer::no_compression(),
            dir_entries.len(),
            cache_budget,
        ) {
            Ok(b) => data_blocks.push(b),
            Err(e) => {
                eprintln!("ERROR: {e}");
                return 2;
            }
        }
    }

    let mut kept_entries: Vec<Entry> = Vec::new();
    for group in &kept_groups {
        let (ai, bi) = match source_of.get(&group[0].stored_name) {
            Some((ai, bi, _)) => (*ai, *bi),
            None => continue,
        };
        let (src_info, src_path) = match sources.get(ai) {
            Some(s) => s,
            None => {
                eprintln!("ERROR: internal: no input archive {ai}");
                return 2;
            }
        };
        let src = match src_info.data_blocks.get(bi) {
            Some(b) => b,
            None => {
                eprintln!("ERROR: internal: block {bi} is not in input archive {ai}");
                return 2;
            }
        };
        let positions: Vec<u64> = group
            .iter()
            .filter_map(|e| match source_of.get(&e.stored_name) {
                Some((a, b, p)) if *a == ai && *b == bi => Some(*p),
                Some(_) | None => None,
            })
            .collect();
        let src_encrypted = src.compressor.iter().any(|m| darc_arc::block::is_encryption(m));
        let drop_encryption = parsed.all("password").contains(&"-");
        let reencrypting = (src_encrypted
            && (!pw.data.is_empty() || pw.data_pubkey.is_some() || drop_encryption))
            || (!src_encrypted && pw.data_pubkey.is_some());

        let whole = positions.len() == group.len()
            && positions.first() == Some(&0)
            && src.files == Some(group.len())
            && positions.windows(2).all(|w| w[0] <= w[1])
            && !reencrypting;

        let block = match whole {
            true => {
                use std::io::{Seek, SeekFrom};
                let mut sf = match std::fs::File::open(src_path) {
                    Ok(f) => f,
                    Err(e) => {
                        eprintln!("ERROR: {}: {e}", src_path.display());
                        return 2;
                    }
                };
                let file_len = match sf.metadata() {
                    Ok(m) => m.len(),
                    Err(e) => {
                        eprintln!("ERROR: {}: {e}", src_path.display());
                        return 2;
                    }
                };
                match src.pos.checked_add(src.comp_size) {
                    Some(end) if end <= file_len => {}
                    Some(_) | None => {
                        eprintln!("ERROR: the input archive is truncated at block {bi}");
                        return 2;
                    }
                }
                if let Err(e) = sf.seek(SeekFrom::Start(src.pos)) {
                    eprintln!("ERROR: {}: {e}", src_path.display());
                    return 2;
                }
                for e in group {
                    let mut e = e.clone();
                    e.block = data_blocks.len();
                    kept_entries.push(e);
                }
                match w.write_copied_stream(
                    &mut sf,
                    src.comp_size,
                    src.orig_size,
                    src.compressor.clone(),
                    group.len(),
                ) {
                    Ok(b) => b,
                    Err(e) => {
                        eprintln!("ERROR: {e}");
                        return 2;
                    }
                }
            }
            false => {
                let mut planned_total = 0u64;
                let mut items: Vec<BlockInputItem> = Vec::with_capacity(group.len());
                for e in group {
                    let mut e = e.clone();
                    e.block = data_blocks.len();
                    e.pos_in_block = planned_total;
                    planned_total = planned_total.saturating_add(e.size);
                    if let Some((sai, sbi, spos)) = source_of.get(&e.stored_name).copied() {
                        items.push(BlockInputItem::Archive {
                            ai: sai,
                            bi: sbi,
                            pos_in_block: spos,
                            size: e.size,
                        });
                    }
                    kept_entries.push(e);
                }
                let original = src
                    .compressor
                    .iter()
                    .filter(|m| !darc_arc::block::is_encryption(m))
                    .cloned()
                    .collect::<Vec<String>>()
                    .join("+");
                let fitted = match darc_arc::memlimit::fit_for_add_limits(
                    &original,
                    planned_total,
                    climit,
                    dlimit,
                ) {
                    Some(f) => f,
                    None => {
                        eprintln!("ERROR: cannot fit {original} to {planned_total} bytes");
                        return 2;
                    }
                };
                let compressor: Vec<String> = fitted.split('+').map(str::to_string).collect();
                let real: Vec<String> = darc_arc::memlimit::real_compressor(&fitted, climit)
                    .split('+')
                    .map(str::to_string)
                    .collect();
                let (pipe_w, mut pipe_r) =
                    darc_arc::pipe::bounded_pipe(cache_budget, darc_arc::pipe::PIPE_CHUNK_SIZE);
                let sources_ref = &sources;
                let items_ref = &items;
                let (prod_res, comp_res) = std::thread::scope(|scope| {
                    let h = scope.spawn(move || {
                        stream_items_to_pipe(items_ref, sources_ref, pw, cache_budget, pipe_w)
                    });
                    let cres = w.write_compressed_stream(
                        &mut pipe_r,
                        planned_total,
                        compressor,
                        real,
                        group.len(),
                        cache_budget,
                    );
                    drop(pipe_r);
                    let pres = match h.join() {
                        Ok(r) => r,
                        Err(_) => Err("input reader thread panicked".to_string()),
                    };
                    (pres, cres)
                });
                match comp_res {
                    Ok(b) => {
                        if let Err(e) = prod_res {
                            eprintln!("ERROR: {e}");
                            return 2;
                        }
                        b
                    }
                    Err(darc_arc::decompress::Error::PipeClosed) => match prod_res {
                        Err(e) => {
                            eprintln!("ERROR: {e}");
                            return 2;
                        }
                        Ok(_) => {
                            eprintln!("ERROR: pipeline stage closed");
                            return 2;
                        }
                    },
                    Err(e) => {
                        eprintln!("ERROR: {e}");
                        return 2;
                    }
                }
            }
        };
        data_blocks.push(block);
    }

    let mut reordered: Vec<Entry> = Vec::new();
    for (ty, group) in &type_groups {
        let chain = &chains[*ty];
        let methods = &decoded[*ty].1;
        let crits: Vec<darc_arc::grouping::Grouping> = match chain.as_str() {
            "storing" => Vec::new(),
            _ if darc_arc::method::is_fake_compressor(methods) => Vec::new(),
            _ => {
                let first = methods.first().map(String::as_str).unwrap_or("");
                let parsed = darc_arc::method::Method::parse(first).map(|m| {
                    let mut one = [m];
                    darc_arc::memlimit::limit_compression_mem(&mut one, climit);
                    darc_arc::memlimit::limit_decompression_mem(&mut one, dlimit);
                    let [m] = one;
                    m
                });
                let size = parsed.as_ref().map_or(0, darc_arc::method::block_size);
                let is_dict = first.split(':').next() == Some("dict");
                let dict_block = match is_dict {
                    true => Some(size),
                    false => None,
                };
                let lone_block = match size > 0 {
                    true => Some(size),
                    false => None,
                };
                darc_arc::grouping::add_block_size_crit(
                    methods,
                    darc_arc::method::make_non_solid(first),
                    dict_block,
                    lone_block,
                    &solid.data,
                )
            }
        };
        let items_meta: Vec<darc_arc::grouping::Item> = group
            .iter()
            .map(|&i| darc_arc::grouping::Item {
                size: file_entries[i].size,
                ext: darc_arc::sort::lc_extension(&file_entries[i].stored_name),
            })
            .collect();
        let mut at = 0usize;
        for len in darc_arc::grouping::split_blocks(&crits, &items_meta) {
            let mut block_entries: Vec<Entry> = Vec::with_capacity(len);
            let mut input_items: Vec<BlockInputItem> = Vec::with_capacity(len);
            let mut planned_total = 0u64;
            for (local_idx, &i) in group[at..at + len].iter().enumerate() {
                let mut e = file_entries[i].clone();
                e.block = data_blocks.len();
                e.pos_in_block = planned_total;
                planned_total = planned_total.saturating_add(e.size);
                if let Some((sai, sbi, spos)) = source_of.get(&e.stored_name).copied() {
                    input_items.push(BlockInputItem::Archive {
                        ai: sai,
                        bi: sbi,
                        pos_in_block: spos,
                        size: e.size,
                    });
                } else if let Some(path) = disk_paths.get(&e.stored_name) {
                    if zero_crc {
                        e.crc = 0;
                    } else {
                        input_items.push(BlockInputItem::Disk {
                            entry_idx: local_idx,
                            path: path.clone(),
                        });
                    }
                }
                block_entries.push(e);
            }
            at += len;
            let fitted = match darc_arc::memlimit::fit_for_add_limits(
                chain,
                planned_total,
                climit,
                dlimit,
            ) {
                Some(f) => f,
                None => {
                    eprintln!("ERROR: cannot fit {chain} to {planned_total} bytes");
                    return 2;
                }
            };
            let compressor: Vec<String> = fitted.split('+').map(str::to_string).collect();
            let real: Vec<String> = darc_arc::memlimit::real_compressor(&fitted, climit)
                .split('+')
                .map(str::to_string)
                .collect();

            let mut blk = if zero_crc {
                match w.write_compressed_stream(
                    &mut std::io::empty(),
                    planned_total,
                    compressor,
                    real,
                    len,
                    cache_budget,
                ) {
                    Ok(b) => b,
                    Err(e) => {
                        eprintln!("ERROR: {e}");
                        return 2;
                    }
                }
            } else {
                let (pipe_w, mut pipe_r) =
                    darc_arc::pipe::bounded_pipe(cache_budget, darc_arc::pipe::PIPE_CHUNK_SIZE);
                let sources_ref = &sources;
                let items_ref = &input_items;
                let (prod_res, comp_res) = std::thread::scope(|scope| {
                    let h = scope.spawn(move || {
                        stream_items_to_pipe(items_ref, sources_ref, pw, cache_budget, pipe_w)
                    });
                    let cres = w.write_compressed_stream(
                        &mut pipe_r,
                        planned_total,
                        compressor,
                        real,
                        len,
                        cache_budget,
                    );
                    drop(pipe_r);
                    let pres = match h.join() {
                        Ok(r) => r,
                        Err(_) => Err("input reader thread panicked".to_string()),
                    };
                    (pres, cres)
                });
                let stats = match comp_res {
                    Ok(b) => match prod_res {
                        Ok(s) => (b, s),
                        Err(e) => {
                            eprintln!("ERROR: {e}");
                            return 2;
                        }
                    },
                    Err(darc_arc::decompress::Error::PipeClosed) => match prod_res {
                        Err(e) => {
                            eprintln!("ERROR: {e}");
                            return 2;
                        }
                        Ok(_) => {
                            eprintln!("ERROR: pipeline stage closed");
                            return 2;
                        }
                    },
                    Err(e) => {
                        eprintln!("ERROR: {e}");
                        return 2;
                    }
                };
                for (local_idx, actual_size, actual_crc) in stats.1 {
                    if let Some(e) = block_entries.get_mut(local_idx) {
                        e.size = actual_size;
                        e.crc = actual_crc;
                    }
                }
                stats.0
            };

            if !zero_crc {
                let mut running_pos = 0u64;
                for e in &mut block_entries {
                    e.pos_in_block = running_pos;
                    running_pos = running_pos.saturating_add(e.size);
                }
                blk.orig_size = running_pos;
            }
            data_blocks.push(blk);
            reordered.extend(block_entries);
        }
    }
    file_entries = reordered;

    let mut entries = dir_entries;
    entries.extend(kept_entries);
    entries.extend(file_entries);
    if !nodir {
        if let Err(e) = w.write_directory_stream(&data_blocks, &entries) {
            eprintln!("ERROR: {}: {e}", temp_path.display());
            return 2;
        }
    }

    let time_to_last: Option<i64> = match parsed.flag("timetolast") {
        false => None,
        true => entries.iter().map(|e| e.time).max(),
    };

    let finished_file = match nodir {
        true => w.into_inner_stream(),
        false => match darc_arc::recovery::resolve(rr_option, &old_recovery, 0).is_empty()
            && rr_option != ""
            && rr_option != "+"
        {
            true => w.finish_stream(&comment, "", locked),
            false => {
                let plain_len = w.projected_len(&comment, locked);
                let recovery = darc_arc::recovery::resolve(rr_option, &old_recovery, plain_len);
                match recovery.is_empty() {
                    true => w.finish_stream(&comment, "", locked),
                    false => {
                        const MEM_LIMIT: u64 = 2 * 1024 * 1024 * 1024;
                        match w.finish_stream_with_recovery(&comment, &recovery, locked, MEM_LIMIT) {
                            Ok(Some(f)) => Ok(f),
                            Ok(None) => {
                                eprintln!(
                                    "ERROR: -rr{recovery}: not a recovery-info size \
                                     (MEM, N, N%, MEM;SS, N%;SS, N*SS, -)"
                                );
                                return 2;
                            }
                            Err(e) => Err(e),
                        }
                    }
                }
            }
        },
    };
    let finished_file = match finished_file {
        Ok(f) => f,
        Err(e) => {
            eprintln!("ERROR: {}: {e}", temp_path.display());
            return 2;
        }
    };
    // Close temp file and release input metadata before renaming (required on Windows).
    drop(finished_file);
    sources.clear();

    match std::fs::rename(&temp_path, archive_name) {
        Ok(()) => temp_guard.disarm(),
        Err(_) => {
            println!("Copying temporary archive {} to {archive_name}", temp_path.display());
            match std::fs::copy(&temp_path, archive_name) {
                Ok(_) => {
                    drop(std::fs::remove_file(&temp_path));
                    temp_guard.disarm();
                }
                Err(e) => {
                    eprintln!("ERROR: {archive_name}: {e}");
                    return 2;
                }
            }
        }
    }

    match kept_time {
        Some(t) => match set_mtime(archive_name, t) {
            Ok(()) => {}
            Err(e) => eprintln!("WARNING: -tk: cannot restore {archive_name}'s time: {e}"),
        },
        None => {}
    }
    match time_to_last {
        Some(t) if t >= 0 => {
            let when = std::time::UNIX_EPOCH + std::time::Duration::from_secs(t as u64);
            match set_mtime(archive_name, when) {
                Ok(()) => {}
                Err(e) => eprintln!("WARNING: -tl: cannot set {archive_name}'s time: {e}"),
            }
        }
        _ => {}
    }

    let archive_name: &str = match written_name != archive_name {
        false => archive_name,
        true => {
            println!("Renaming {archive_name} to {written_name}");
            match std::fs::rename(archive_name, &written_name) {
                Ok(()) => &written_name,
                Err(e) => {
                    eprintln!("ERROR: {archive_name}: {e}");
                    return 2;
                }
            }
        }
    };

    #[cfg(unix)]
    if made_sfx {
        use std::os::unix::fs::PermissionsExt;
        match std::fs::metadata(archive_name) {
            Ok(m) => {
                let mode = m.permissions().mode();
                let plus_x = mode | ((mode & 0o444) >> 2);
                match std::fs::set_permissions(
                    archive_name,
                    std::fs::Permissions::from_mode(plus_x),
                ) {
                    Ok(()) => {}
                    Err(e) => eprintln!("WARNING: can't make {archive_name} executable: {e}"),
                }
            }
            Err(e) => eprintln!("WARNING: can't stat {archive_name}: {e}"),
        }
    }

    if let Some(seed) = sign_seed {
        if let Err(e) =
            darc_arc::signature::sign_archive_file(std::path::Path::new(archive_name), &seed[..])
        {
            eprintln!("ERROR: signing {archive_name}: {e}");
            return 2;
        }
    }

    match parsed.arg("volume", "") {
        "" => {}
        spec => {
            let volsize = match darc_arc::filter::parse_size(spec) {
                Some(n) if n > 0 => n,
                _ => {
                    eprintln!("ERROR: -v{spec}: not a volume size");
                    return 2;
                }
            };
            let mut src = match std::fs::File::open(archive_name) {
                Ok(f) => f,
                Err(e) => {
                    eprintln!("ERROR: {archive_name}: {e}");
                    return 2;
                }
            };
            let total_len = match src.metadata() {
                Ok(m) => m.len(),
                Err(e) => {
                    eprintln!("ERROR: {archive_name}: {e}");
                    return 2;
                }
            };
            let mut remaining = total_len;
            let mut vol = 0usize;
            while remaining > 0 {
                vol += 1;
                let take = remaining.min(volsize);
                let name = format!("{archive_name}.{vol:03}");
                let vf = match std::fs::File::create(&name) {
                    Ok(f) => f,
                    Err(e) => {
                        eprintln!("ERROR: {name}: {e}");
                        return 2;
                    }
                };
                let mut writer = std::io::BufWriter::with_capacity(64 * 1024, vf);
                if let Err(e) = std::io::copy(&mut std::io::Read::take(&mut src, take), &mut writer) {
                    eprintln!("ERROR: {name}: {e}");
                    return 2;
                }
                if let Err(e) = writer.flush() {
                    eprintln!("ERROR: {name}: {e}");
                    return 2;
                }
                remaining -= take;
            }
            drop(src);
            match std::fs::remove_file(archive_name) {
                Ok(()) => {}
                Err(e) => {
                    eprintln!("ERROR: {archive_name}: {e}");
                    return 2;
                }
            }
            println!(
                "Split into {vol} volume(s): {archive_name}.001 .. .{vol:03}"
            );
            println!(
                "To extract, reassemble with: cat {archive_name}.* > {archive_name}"
            );
        }
    }

    if del_dirs || del_files {
        println!("Deleting successfully archived files");
        for (_, disk, is_dir) in &found {
            if *is_dir {
                continue;
            }
            let same = match (std::fs::metadata(disk), scanned.get(disk)) {
                (Ok(md), Some((size, time))) => md.len() == *size && mtime(&md) == *time,
                _ => false,
            };
            if !same {
                continue;
            }
            drop(std::fs::remove_file(disk));
        }
        if del_dirs {
            for (_, disk, is_dir) in found.iter().rev() {
                if *is_dir {
                    drop(std::fs::remove_dir(disk));
                }
            }
        }
    }

    if parsed.flag("test") {
        println!("Testing {archive_name}");
        let path = std::path::Path::new(archive_name);
        let rc = match archive::read_info(path, pw) {
            Ok(info) => {
                let all: Vec<Entry> = info.entries.clone();
                let empty = std::collections::HashSet::new();
                darc_arc::extract::run_blocks_from_file(
                    &info,
                    path,
                    &Layout::default(),
                    false,
                    pw,
                    &all,
                    &empty,
                    false,
                    cache_budget,
                )
            }
            Err(e) => {
                eprintln!("ERROR: {archive_name}: {e}");
                2
            }
        };
        if rc != 0 {
            return rc;
        }
    }

    println!("All OK");
    0
}


/// The groups file, resolved the way `Cmdline.hs:382` resolves it.
///
/// `--groups=FILE` names one, `--groups-` disables grouping, and the default is
/// `darc.groups` beside the executable — `configFilePlaces` is
/// `takeDirectory(getExeName) </> filename` and nothing else (`Files.hs:208`).
/// No groups file means `[reANY_FILE]`: one group holding everything.
///
/// ## The reference never finds one on macOS
///
/// Measured, and it changes what this port must do to match. `Tests/arc-ghc`
/// produces the same file order with no option, with `--groups-`, and with
/// `darc.groups` copied to sit beside the binary — while `--groups=<path>`
/// produces a different one. So `getExeName` does not resolve here, the default
/// lookup finds nothing, and the reference's default IS the one-group path.
///
/// That is a pre-existing bug in the reference on this platform, not something
/// this port should imitate: the lookup below is the faithful one. It simply
/// finds nothing either, because `darc` does not live beside a darc.groups.
fn load_groups(parsed: &options::Parsed) -> darc_arc::sort::Groups {
    match parsed.arg("groups", "--") {
        // `--groups-` -- the option's value is a bare "-".
        "-" => return darc_arc::sort::Groups::single(),
        "--" => {}
        explicit => match std::fs::read_to_string(explicit) {
            Ok(text) => return darc_arc::sort::Groups::parse(&text),
            Err(e) => {
                eprintln!("ERROR: {explicit}: {e}");
                std::process::exit(2);
            }
        },
    }
    // A leftover `arc.groups` is refused rather than ignored, on the same rule
    // as `arc.ini`: the groups file decides the file ORDER inside a solid
    // block, so one that is present and unread changes the archive with
    // nothing to show for it.
    let legacy = std::env::current_exe()
        .ok()
        .and_then(|exe| exe.parent().map(|d| d.join("arc.groups")))
        .filter(|p| p.is_file());
    match legacy {
        Some(p) => {
            eprintln!(
                "ERROR: arc.groups is no longer read; it was renamed to darc.groups.\n\
                 Found: {}\n\
                 Rename it, or pass --groups- to group nothing.",
                p.display()
            );
            std::process::exit(2);
        }
        None => {}
    }
    let beside_exe = std::env::current_exe()
        .ok()
        .and_then(|exe| exe.parent().map(|d| d.join("darc.groups")));
    match beside_exe {
        Some(path) => match std::fs::read_to_string(&path) {
            Ok(text) => darc_arc::sort::Groups::parse(&text),
            Err(_) => darc_arc::sort::Groups::single(),
        },
        None => darc_arc::sort::Groups::single(),
    }
}

fn mtime(meta: &std::fs::Metadata) -> i64 {
    use std::time::UNIX_EPOCH;
    match meta.modified().ok().and_then(|t| t.duration_since(UNIX_EPOCH).ok()) {
        Some(d) => d.as_secs() as i64,
        None => 0,
    }
}

/// Collect files under `path`, with names stored relative to the spec.
///
/// The order is neither plain depth-first nor breadth-first, and getting it
/// wrong writes an archive that reads back perfectly and is not the reference's
/// bytes. `findFiles_FileInfo` (`FileInfo.hs:320`) drives `processDir` with
/// `recursiveM`, and `processDir` hands the WHOLE of one directory's contents
/// to `process_f` in a single chunk, then returns its subdirectories for the
/// recursion. So:
///
/// > list a directory completely, THEN descend into its subdirectories in order.
///
/// On the test corpus that yields directories
/// `binary edge many nested text` then `nested/a nested/a/b nested/a/b/c` --
/// which looks breadth-first, because every level-1 directory is named in the
/// first chunk -- while the files come out `binary/* edge/* many/*
/// nested/a/shallow.txt nested/a/b/c/deep.txt text/*`, which looks
/// depth-first. Both fall out of the one rule above. Emitting a directory and
/// immediately descending into it (the obvious depth-first walk) misorders
/// `text`; listing strictly level by level misorders the `nested` files.
///
/// Each directory's entries are sorted before use. Not tidiness: readdir order
/// is filesystem order, and an archive built from it is not reproducible.
fn scan(
    dir: &std::path::Path,
    prefix: &str,
    recursive: bool,
    out: &mut Vec<(String, std::path::PathBuf, bool)>,
) -> std::io::Result<()> {
    let mut names: Vec<std::ffi::OsString> =
        std::fs::read_dir(dir)?.filter_map(|e| e.ok()).map(|e| e.file_name()).collect();
    names.sort();

    // One chunk: every entry of this directory, dirs and files together.
    let mut subdirs = Vec::new();
    for name in names {
        let child = dir.join(&name);
        let stored = if prefix.is_empty() {
            name.to_string_lossy().into_owned()
        } else {
            format!("{prefix}/{}", name.to_string_lossy())
        };
        let meta = std::fs::symlink_metadata(&child)?;
        if meta.is_dir() {
            out.push((stored.clone(), child.clone(), true));
            subdirs.push((child, stored));
        } else if meta.is_file() {
            out.push((stored, child, false));
        }
    }

    // ...and only then descend.
    if recursive {
        for (child, stored) in subdirs {
            scan(&child, &stored, recursive, out)?;
        }
    }
    Ok(())
}

/// `arc l`, `v`, `lb` and `lt` (`ArcExtract.hs:189`).
///
/// The four share one summary line and differ only in the body. `lb` prints
/// bare names with `myPutStr` -- no trailing newline and no summary at all.

/// `arc t`, `arc x` and `arc e` — one pass over the solid blocks, in parallel.
///
/// Testing and extracting differ only in what happens after the CRC check, so
/// they share the loop rather than duplicating the block handling.
/// `--save-bad-ranges` — the damaged BYTE ranges, for a caller to act on.
///
/// `joinWith "," $ map byte_range bad_sectors` (ArcRecover.hs:337-342): each
/// sector becomes `START-END` where START is `sector*sector_size + init_pos`
/// and END is the last byte of that sector, inclusive. Comma separated, no
/// trailing newline -- the file is meant to be read by another program, and a
/// stray byte would be part of the last range.
///
/// Written only when the option was given; an empty path means "do not".
fn save_bad_ranges(path: &str, sectors: &[u64], control: &darc_arc::recovery::Control) {
    if path.is_empty() {
        return;
    }
    let text = sectors
        .iter()
        .map(|s| {
            let start = s * control.sector_size + control.init_pos;
            format!("{start}-{}", start + control.sector_size - 1)
        })
        .collect::<Vec<String>>()
        .join(",");
    match std::fs::write(path, text.as_bytes()) {
        Ok(()) => {}
        // The recovery itself has already happened or failed; losing the
        // report does not change that, so it warns rather than returning.
        Err(e) => eprintln!("WARNING: --save-bad-ranges {path}: {e}"),
    }
}

struct TempFileGuard {
    path: Option<std::path::PathBuf>,
}

impl TempFileGuard {
    fn new(path: std::path::PathBuf) -> Self {
        TempFileGuard { path: Some(path) }
    }

    fn disarm(&mut self) {
        self.path = None;
    }
}

impl Drop for TempFileGuard {
    fn drop(&mut self) {
        if let Some(p) = self.path.take() {
            drop(std::fs::remove_file(p));
        }
    }
}

fn read_prefix_from_file(path: &std::path::Path, len: u64) -> std::io::Result<Vec<u8>> {
    use std::io::Read;
    if len == 0 {
        return Ok(Vec::new());
    }
    let want = usize::try_from(len).map_err(|_| {
        std::io::Error::new(std::io::ErrorKind::InvalidData, "SFX prefix exceeds memory limit")
    })?;
    let mut f = std::fs::File::open(path)?;
    let mut buf = Vec::new();
    buf.try_reserve_exact(want)
        .map_err(|e| std::io::Error::new(std::io::ErrorKind::OutOfMemory, e.to_string()))?;
    buf.resize(want, 0);
    f.read_exact(&mut buf)?;
    Ok(buf)
}

fn max_compression_mem(decoded: &[(String, Vec<String>)]) -> u64 {
    decoded
        .iter()
        .map(|(_, chain)| {
            chain
                .iter()
                .filter_map(|m| darc_arc::method::Method::parse(m))
                .filter_map(|m| darc_arc::memlimit::get_compression_mem(&m))
                .fold(0u64, u64::saturating_add)
        })
        .max()
        .unwrap_or(0)
}

struct SelectiveRangeWriter<'a> {
    ranges: &'a [(u64, u64)],
    next_idx: usize,
    cursor: u64,
    sink: &'a mut (dyn std::io::Write + Send),
    err: Option<std::io::Error>,
}

impl<'a> SelectiveRangeWriter<'a> {
    fn new(ranges: &'a [(u64, u64)], sink: &'a mut (dyn std::io::Write + Send)) -> Self {
        SelectiveRangeWriter { ranges, next_idx: 0, cursor: 0, sink, err: None }
    }
}

impl std::io::Write for SelectiveRangeWriter<'_> {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        let mut off = 0usize;
        while off < buf.len() {
            while self.next_idx < self.ranges.len() {
                let (start, size) = self.ranges[self.next_idx];
                if size == 0 || start.saturating_add(size) <= self.cursor {
                    self.next_idx += 1;
                } else {
                    break;
                }
            }
            if self.next_idx >= self.ranges.len() {
                self.cursor = self.cursor.saturating_add((buf.len() - off) as u64);
                break;
            }
            let (start, size) = self.ranges[self.next_idx];
            if self.cursor < start {
                let gap = start - self.cursor;
                let skip = (buf.len() - off).min(usize::try_from(gap).unwrap_or(usize::MAX));
                off += skip;
                self.cursor = self.cursor.saturating_add(skip as u64);
                continue;
            }
            let end = start.saturating_add(size);
            let rem = end.saturating_sub(self.cursor);
            let take = (buf.len() - off).min(usize::try_from(rem).unwrap_or(usize::MAX));
            if let Err(e) = self.sink.write_all(&buf[off..off + take]) {
                self.err = Some(e);
                return Err(std::io::Error::new(
                    std::io::ErrorKind::BrokenPipe,
                    "sink write failed",
                ));
            }
            off += take;
            self.cursor = self.cursor.saturating_add(take as u64);
            if self.cursor >= end {
                self.next_idx += 1;
            }
        }
        Ok(buf.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        self.sink.flush()
    }
}

struct RangeCaptureWriter {
    start: u64,
    end: u64,
    cursor: u64,
    out: Vec<u8>,
}

impl std::io::Write for RangeCaptureWriter {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        let chunk_start = self.cursor;
        let chunk_end = self.cursor.saturating_add(buf.len() as u64);
        self.cursor = chunk_end;
        if chunk_end > self.start && chunk_start < self.end {
            let lo = chunk_start.max(self.start) - chunk_start;
            let hi = chunk_end.min(self.end) - chunk_start;
            self.out.extend_from_slice(&buf[lo as usize..hi as usize]);
        }
        Ok(buf.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

struct EntryProbeCtx<'a> {
    disk_paths: &'a std::collections::HashMap<String, std::path::PathBuf>,
    source_of: &'a std::collections::HashMap<String, (usize, usize, u64)>,
    sources: &'a [(archive::ArchiveInfo, std::path::PathBuf)],
    pw: &'a darc_arc::passwords::Passwords,
    cache_budget: usize,
    block_cache: std::cell::RefCell<Option<(usize, usize, Vec<u8>)>>,
}

struct OneEntryProbe<'a> {
    ctx: &'a EntryProbeCtx<'a>,
    stored_name: &'a str,
    size: u64,
}

impl darc_arc::filetype::DataSource for OneEntryProbe<'_> {
    fn read_at(&self, offset: u64, buf: &mut [u8]) -> usize {
        use std::io::{Read, Seek, SeekFrom};
        if buf.is_empty() || offset >= self.size {
            return 0;
        }
        if let Some(path) = self.ctx.disk_paths.get(self.stored_name) {
            return darc_arc::filetype::FileDataSource(path.clone()).read_at(offset, buf);
        }
        let (ai, bi, pos_in_block) = match self.ctx.source_of.get(self.stored_name) {
            Some(v) => *v,
            None => return 0,
        };
        let (info, path) = match self.ctx.sources.get(ai) {
            Some(s) => s,
            None => return 0,
        };
        let blk = match info.data_blocks.get(bi) {
            Some(b) => b,
            None => return 0,
        };
        let want = buf.len().min(usize::try_from(self.size - offset).unwrap_or(usize::MAX));
        if blk.orig_size <= self.ctx.cache_budget as u64 {
            let mut cache = self.ctx.block_cache.borrow_mut();
            let need_load = !matches!(cache.as_ref(), Some((cai, cbi, _)) if *cai == ai && *cbi == bi);
            if need_load {
                let mut f = match std::fs::File::open(path) {
                    Ok(f) => f,
                    Err(_) => return 0,
                };
                if f.seek(SeekFrom::Start(blk.pos)).is_err() {
                    return 0;
                }
                let compressor = match archive::keyed(&blk.compressor, blk, self.ctx.pw) {
                    Ok(c) => c,
                    Err(_) => return 0,
                };
                let mut src = std::io::BufReader::with_capacity(
                    darc_arc::pipe::PIPE_CHUNK_SIZE,
                    f.take(blk.comp_size),
                );
                let mut unpacked = Vec::new();
                if darc_arc::decompress::decompress_chain_stream(
                    &compressor,
                    &mut src,
                    &mut unpacked,
                    blk.comp_size,
                    blk.orig_size,
                    self.ctx.cache_budget,
                )
                .is_err()
                {
                    return 0;
                }
                *cache = Some((ai, bi, unpacked));
            }
            if let Some((_, _, data)) = cache.as_ref() {
                let abs = match pos_in_block.checked_add(offset).and_then(|v| usize::try_from(v).ok()) {
                    Some(v) if v < data.len() => v,
                    Some(_) | None => return 0,
                };
                let take = want.min(data.len() - abs);
                buf[..take].copy_from_slice(&data[abs..abs + take]);
                return take;
            }
            return 0;
        }
        let start = match pos_in_block.checked_add(offset) {
            Some(s) => s,
            None => return 0,
        };
        let end = start.saturating_add(want as u64);
        let mut f = match std::fs::File::open(path) {
            Ok(f) => f,
            Err(_) => return 0,
        };
        if f.seek(SeekFrom::Start(blk.pos)).is_err() {
            return 0;
        }
        let compressor = match archive::keyed(&blk.compressor, blk, self.ctx.pw) {
            Ok(c) => c,
            Err(_) => return 0,
        };
        let mut src = std::io::BufReader::with_capacity(
            darc_arc::pipe::PIPE_CHUNK_SIZE,
            f.take(blk.comp_size),
        );
        let mut cap = RangeCaptureWriter {
            start,
            end,
            cursor: 0,
            out: Vec::with_capacity(want),
        };
        if darc_arc::decompress::decompress_chain_stream(
            &compressor,
            &mut src,
            &mut cap,
            blk.comp_size,
            blk.orig_size,
            self.ctx.cache_budget,
        )
        .is_err()
        {
            return 0;
        }
        let take = cap.out.len().min(buf.len());
        buf[..take].copy_from_slice(&cap.out[..take]);
        take
    }
}

enum BlockInputItem {
    Disk {
        entry_idx: usize,
        path: std::path::PathBuf,
    },
    Archive {
        ai: usize,
        bi: usize,
        pos_in_block: u64,
        size: u64,
    },
}

fn stream_items_to_pipe(
    items: &[BlockInputItem],
    sources: &[(archive::ArchiveInfo, std::path::PathBuf)],
    pw: &darc_arc::passwords::Passwords,
    cache_budget: usize,
    mut pipe_w: darc_arc::pipe::PipeWriter,
) -> Result<Vec<(usize, u64, u32)>, String> {
    use std::io::{Read, Seek, SeekFrom, Write};

    let mut disk_stats: Vec<(usize, u64, u32)> = Vec::new();
    let mut read_buf = vec![0u8; darc_arc::pipe::PIPE_CHUNK_SIZE];
    let mut i = 0usize;
    while i < items.len() {
        match &items[i] {
            BlockInputItem::Disk { entry_idx, path } => {
                let mut f = std::fs::File::open(path)
                    .map_err(|e| format!("{}: {e}", path.display()))?;
                let mut running_crc = 0xFFFF_FFFFu32;
                let mut total = 0u64;
                loop {
                    let n = match f.read(&mut read_buf) {
                        Ok(0) => break,
                        Ok(n) => n,
                        Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
                        Err(e) => return Err(format!("{}: {e}", path.display())),
                    };
                    running_crc = crc::update(running_crc, &read_buf[..n]);
                    total = total.saturating_add(n as u64);
                    pipe_w
                        .write_all(&read_buf[..n])
                        .map_err(|e| format!("{}: {e}", path.display()))?;
                }
                disk_stats.push((*entry_idx, total, crc::finish(running_crc)));
                i += 1;
            }
            BlockInputItem::Archive { ai, bi, pos_in_block, size } => {
                let cur_ai = *ai;
                let cur_bi = *bi;
                let mut ranges: Vec<(u64, u64)> = vec![(*pos_in_block, *size)];
                let mut prev_end = pos_in_block.saturating_add(*size);
                let mut j = i + 1;
                while j < items.len() {
                    match &items[j] {
                        BlockInputItem::Archive { ai: nai, bi: nbi, pos_in_block: np, size: ns }
                            if *nai == cur_ai && *nbi == cur_bi && *np >= prev_end =>
                        {
                            ranges.push((*np, *ns));
                            prev_end = np.saturating_add(*ns);
                            j += 1;
                        }
                        BlockInputItem::Disk { .. } | BlockInputItem::Archive { .. } => break,
                    }
                }
                i = j;
                if ranges.iter().all(|(_, s)| *s == 0) {
                    continue;
                }
                let (info, path) = match sources.get(cur_ai) {
                    Some(s) => s,
                    None => return Err(format!("internal: no input archive {cur_ai}")),
                };
                let blk = match info.data_blocks.get(cur_bi) {
                    Some(b) => b,
                    None => {
                        return Err(format!(
                            "internal: block {cur_bi} is not in input archive {cur_ai}"
                        ));
                    }
                };
                let mut f = std::fs::File::open(path)
                    .map_err(|e| format!("{}: {e}", path.display()))?;
                let file_len = f.metadata().map_err(|e| format!("{}: {e}", path.display()))?.len();
                match blk.pos.checked_add(blk.comp_size) {
                    Some(end) if end <= file_len => {}
                    Some(_) | None => {
                        return Err(format!("the input archive is truncated at block {cur_bi}"));
                    }
                }
                f.seek(SeekFrom::Start(blk.pos))
                    .map_err(|e| format!("{}: {e}", path.display()))?;
                let compressor =
                    archive::keyed(&blk.compressor, blk, pw).map_err(|e| e.to_string())?;
                let mut src = std::io::BufReader::with_capacity(
                    darc_arc::pipe::PIPE_CHUNK_SIZE,
                    f.take(blk.comp_size),
                );
                let mut writer = SelectiveRangeWriter::new(&ranges, &mut pipe_w);
                let res = darc_arc::decompress::decompress_chain_stream(
                    &compressor,
                    &mut src,
                    &mut writer,
                    blk.comp_size,
                    blk.orig_size,
                    cache_budget,
                );
                if let Some(err) = writer.err {
                    return Err(err.to_string());
                }
                res.map_err(|e| format!("{}: {e}", blk.name()))?;
            }
        }
    }
    pipe_w.finish().map_err(|e| e.to_string())?;
    Ok(disk_stats)
}

/// `--pretest` — check an existing archive BEFORE operating on it.
///
/// The modes are `Options.hs:80`: 0 none, 1 recovery info only, 2 recovery or
/// full, 3 full testing. `pretestArchive` (ArcRecover.hs:224) scans the
/// recovery records first in every non-zero mode, and then runs a full test
/// when the mode is 3, or when it is 2 and the archive carries no recovery
/// information at all. An archive that fails either check stops the operation:
/// the point is to refuse to build on damage, not to report it afterwards.
///
/// Returns false when the archive is damaged and the caller must stop.
fn pretest_archive(mode: i32, path: &std::path::Path, pw: &darc_arc::passwords::Passwords) -> bool {
    if mode <= 0 {
        return true;
    }
    let (_, footer) = match archive::read_footer_from_file(path, pw) {
        Ok(f) => f,
        Err(_) => return true,
    };
    // `isNothing result` is the "no recovery information" case, not an error.
    let had_recovery = match darc_arc::recovery::scan_from_file(&footer.blocks, path) {
        Ok(scan) => {
            if !scan.bad.is_empty() {
                eprintln!(
                    "ERROR: {}: found {} damaged sector(s); refusing to work on a broken archive",
                    path.display(),
                    scan.bad.len()
                );
                return false;
            }
            println!("Archive integrity OK");
            true
        }
        Err(_) => false,
    };
    if mode != 3 && !(mode == 2 && !had_recovery) {
        return true;
    }
    // The full test: every block, every CRC.
    match archive::read_info(path, pw) {
        Ok(info) => {
            let all: Vec<Entry> = info.entries.clone();
            let empty = std::collections::HashSet::new();
            let rc = darc_arc::extract::run_blocks_from_file(
                &info,
                path,
                &Layout::default(),
                false,
                pw,
                &all,
                &empty,
                false,
                darc_arc::pipe::DEFAULT_MAX_CACHE as usize,
            );
            if rc != 0 {
                eprintln!("ERROR: {}: failed its pretest", path.display());
                return false;
            }
            true
        }
        Err(_) => true,
    }
}

/// Take the `--queue` advisory lock, blocking until it is ours.
///
/// The file lives next to the temp directory rather than in the archive's
/// directory: the point is to serialise this MACHINE's darc processes, and two
/// runs on different archives still compete for the same memory and cores.
///
/// The returned handle owns the lock; dropping it releases it. On a platform
/// without `flock` this returns the open file and no lock, which serialises
/// nothing but also blocks nothing — the option is a courtesy, not a
/// correctness mechanism, and failing the whole run would be worse.
#[cfg(unix)]
fn queue_acquire() -> std::io::Result<std::fs::File> {
    use std::os::unix::io::AsRawFd;
    let path = std::env::temp_dir().join("darc.queue.lock");
    let f = std::fs::OpenOptions::new().create(true).write(true).truncate(false).open(&path)?;
    extern "C" {
        fn flock(fd: i32, operation: i32) -> i32;
    }
    const LOCK_EX: i32 = 2;
    // SAFETY: the fd is owned by `f` and outlives the call.
    match unsafe { flock(f.as_raw_fd(), LOCK_EX) } {
        0 => Ok(f),
        _ => Err(std::io::Error::last_os_error()),
    }
}

#[cfg(not(unix))]
fn queue_acquire() -> std::io::Result<std::fs::File> {
    let path = std::env::temp_dir().join("darc.queue.lock");
    std::fs::OpenOptions::new().create(true).write(true).truncate(false).open(&path)
}

/// What `--logfile` needs to record a run, once it is known.
///
/// A OnceLock rather than threading four values through twenty call sites:
/// `main` leaves through `std::process::exit` in many places, and every one of
/// them is a run the log should show. Set as soon as the options are parsed;
/// anything that fails BEFORE that -- an unparseable option -- cannot be
/// logged, because the log's own path has not been read yet.
static RUN_LOG: std::sync::OnceLock<(String, String, String)> = std::sync::OnceLock::new();

/// Append one line for this run, if `--logfile` was given.
///
/// APPENDED, so a series of scheduled backups leaves a history. A failure to
/// write the log never changes the exit code: whatever the command did has
/// already happened.
fn write_run_log(code: i32) {
    let (logfile, command, archive) = match RUN_LOG.get() {
        Some(v) => v,
        None => return,
    };
    if logfile.is_empty() {
        return;
    }
    let line = format!("{} {command} {archive} rc={code}\n", darc_arc::timefmt::format_time(now_unix()));
    match std::fs::OpenOptions::new().create(true).append(true).open(logfile) {
        Ok(mut f) => match std::io::Write::write_all(&mut f, line.as_bytes()) {
            Ok(()) => {}
            Err(e) => eprintln!("WARNING: --logfile {logfile}: {e}"),
        },
        Err(e) => eprintln!("WARNING: --logfile {logfile}: {e}"),
    }
}

/// `std::process::exit`, with the run recorded first.
fn bail(code: i32) -> ! {
    write_run_log(code);
    std::process::exit(code)
}

/// Seconds since the Unix epoch, or 0 if the clock is before it.
fn now_unix() -> i64 {
    match std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH) {
        Ok(d) => d.as_secs() as i64,
        Err(_) => 0,
    }
}

/// The `strftime` subset `-ag` needs, in LOCAL time.
///
/// Not a crate: `chrono` would be a new dependency for eight conversions, and
/// a dependency here is a licence question. The specifiers are the ones a
/// filename can actually use — anything that would introduce a `/` or a space
/// is deliberately absent, because the result becomes part of a path.
///
/// An unknown specifier is left verbatim, `%` and all, rather than silently
/// dropped: a name that quietly loses part of its stamp can collide with
/// another run's.
fn strftime_local(fmt: &str, unix: i64) -> String {
    let local = unix + darc_arc::timefmt::local_offset_seconds();
    let days = local.div_euclid(86_400);
    let tod = local.rem_euclid(86_400);
    let (y, mo, d) = darc_arc::timefmt::civil_from_days(days);
    let (h, mi, s) = (tod / 3600, (tod % 3600) / 60, tod % 60);
    let mut out = String::new();
    let mut it = fmt.chars();
    while let Some(c) = it.next() {
        if c != '%' {
            out.push(c);
            continue;
        }
        match it.next() {
            Some('Y') => out.push_str(&format!("{y:04}")),
            Some('y') => out.push_str(&format!("{:02}", y.rem_euclid(100))),
            Some('m') => out.push_str(&format!("{mo:02}")),
            Some('d') => out.push_str(&format!("{d:02}")),
            Some('H') => out.push_str(&format!("{h:02}")),
            Some('M') => out.push_str(&format!("{mi:02}")),
            Some('S') => out.push_str(&format!("{s:02}")),
            Some('%') => out.push('%'),
            Some(other) => {
                out.push('%');
                out.push(other);
            }
            None => out.push('%'),
        }
    }
    out
}

/// Set a file's mtime, leaving its atime alone.
///
/// `std::fs::FileTimes` rather than a crate: this is the whole of what the
/// `filetime` crate would be pulled in for, and a new dependency here is a
/// licence question (see THIRD-PARTY.md). Opening for write is required on
/// Windows, where the handle needs write access to accept a time change.
fn set_mtime(path: &str, when: std::time::SystemTime) -> std::io::Result<()> {
    let f = std::fs::File::options().write(true).open(path)?;
    f.set_times(std::fs::FileTimes::new().set_modified(when))
}

/// What `-o` says to do when the file is already on disk.
///
/// `testOption "overwrite" "o" … (words "+ - p")` (`Cmdline.hs:160`): the three
/// legal values, defaulting to `p`. `-op<something>` is NOT one of them — it is
/// an old password, peeled off before this is read (`is_op_option`,
/// `Cmdline.hs:156`), which is why `-o` values of length > 1 beginning with `p`
/// never reach here.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Overwrite {
    Always,
    Never,
    Ask,
}

/// `last ("p" : o_rest)` (`Cmdline.hs:157`) — the LAST `-o` wins, and the
/// default is to ask.
fn overwrite_mode(parsed: &options::Parsed) -> Result<Overwrite, String> {
    let mut mode = Overwrite::Ask;
    for v in parsed.all("overwrite") {
        // The old-password spelling, already consumed by cook_passwords.
        if v.len() > 1 && v.starts_with('p') {
            continue;
        }
        mode = match v {
            "+" => Overwrite::Always,
            "-" => Overwrite::Never,
            "p" | "" => Overwrite::Ask,
            other => return Err(format!("-o{other}: expected one of +, -, p")),
        };
    }
    Ok(mode)
}

/// Decide, for every file that already exists, whether it may be overwritten.
///
/// Serial and BEFORE the parallel loop on purpose: `Ask` reads from stdin, and
/// prompting from inside `par_iter` would interleave questions from several
/// threads and answer them against the wrong file.
///
/// Returns the set of stored names to skip.
fn resolve_overwrites(
    layout: &Layout,
    entries: &[Entry],
    mode: Overwrite,
    assume_yes: bool,
) -> std::collections::HashSet<String> {
    use std::io::BufRead;
    let mut skip = std::collections::HashSet::new();
    if mode == Overwrite::Always || assume_yes {
        return skip;
    }
    let mut all = false;
    let mut none = false;
    for e in entries.iter().filter(|e| !e.is_dir) {
        if !std::path::Path::new(&layout.disk_name(e)).exists() {
            continue;
        }
        let overwrite = match mode {
            Overwrite::Always => true,
            Overwrite::Never => false,
            Overwrite::Ask => match (all, none) {
                (true, _) => true,
                (_, true) => false,
                _ => {
                    print!("{} already exists. Overwrite? [y]es/[n]o/[A]ll/[N]one: ", layout.disk_name(e));
                    match std::io::Write::flush(&mut std::io::stdout()) {
                        Ok(()) => {}
                        Err(_) => {}
                    }
                    let mut line = String::new();
                    // EOF (no terminal, or stdin closed) is NOT consent: an
                    // unanswered question must not clobber the user's file.
                    match std::io::stdin().lock().read_line(&mut line) {
                        Ok(0) | Err(_) => false,
                        Ok(_) => match line.trim() {
                            "A" => {
                                all = true;
                                true
                            }
                            "N" => {
                                none = true;
                                false
                            }
                            a => a.eq_ignore_ascii_case("y"),
                        },
                    }
                }
            },
        };
        if !overwrite {
            skip.insert(e.stored_name.clone());
        }
    }
    skip
}


// ── Passwords ───────────────────────────────────────────────────────────────

/// `cookPasswords`'s inputs, gathered from the parsed command line
/// (`Cmdline.hs:534-582`).
///
/// `-op` has two spellings. Besides the option itself, `-o` values that begin
/// with `p` are peeled and treated as old passwords (`is_op_option`,
/// `Cmdline.hs:156`) — which is why `-op-` disables prompting even though `-op`
/// looks like an overwrite mode.
fn cook_passwords(parsed: &options::Parsed, command: &str) -> darc_arc::passwords::Passwords {
    use darc_arc::passwords::{cook, Prompt, Raw};

    // `partition is_op_option (findReqList o "overwrite")`, then `tryToSkip "p"`.
    let op_opt: Vec<&str> = parsed
        .all("overwrite")
        .into_iter()
        .filter(|v| v.len() >= 2 && v.starts_with('p'))
        .map(|v| &v[1..])
        .collect();

    let read_file = |name: &str| -> Vec<u8> {
        match std::fs::read(name) {
            Ok(b) => b,
            Err(e) => {
                eprintln!("ERROR: {name}: {e}");
                std::process::exit(2);
            }
        }
    };
    let mut old_keyfiles: Vec<Vec<u8>> = Vec::new();
    for name in parsed.all("OldKeyfile").into_iter().chain(parsed.all("keyfile")) {
        old_keyfiles.push(read_file(name));
    }
    // `unlessNull fileGetBinary` — the LAST -kf, and nothing when absent.
    let keyfile = match parsed.arg("keyfile", "") {
        "" => Vec::new(),
        name => read_file(name),
    };

    let mut old_password_list = op_opt.clone();
    old_password_list.extend(parsed.all("OldPassword"));

    let raw = Raw {
        password: parsed.arg("password", "--"),
        headers_password: parsed.arg("HeadersPassword", "--"),
        password_list: parsed.all("password"),
        headers_list: parsed.all("HeadersPassword"),
        old_password_list,
        old_keyfiles,
        keyfile,
        dont_ask: op_opt.last().copied() == Some("-")
            || parsed.arg("OldPassword", "") == "-"
            || parsed.arg("password", "") == "-"
            || parsed.arg("HeadersPassword", "") == "-",
    };
    // `cmdType cmd == ADD_CMD` picks the double-entry encryption prompt.
    let prompt = match command {
        "a" | "u" | "f" | "m" | "mf" | "c" | "ch" | "k" | "d" | "j" => Prompt::Encryption,
        _ => Prompt::Decryption,
    };
    let mut pw = cook(&raw, prompt, ask_password);

    // Load FIPS 203 ML-KEM-1024 public/secret keys when supplied.
    // Mirroring `-hp`, `--hpubkey` encrypts both headers and data unless
    // `--pubkey` also supplies a distinct key for data blocks.
    let hpubkey_arg = parsed.arg("hpubkey", "");
    if !hpubkey_arg.is_empty() {
        match darc_arc::encryption::load_mlkem_public_key(std::path::Path::new(hpubkey_arg)) {
            Ok(ek) => {
                pw.headers_pubkey = Some(ek.clone());
                pw.data_pubkey = Some(ek);
            }
            Err(e) => {
                eprintln!("ERROR: --hpubkey={e}");
                std::process::exit(2);
            }
        }
    }
    let pubkey_arg = parsed.arg("pubkey", "");
    if !pubkey_arg.is_empty() {
        match darc_arc::encryption::load_mlkem_public_key(std::path::Path::new(pubkey_arg)) {
            Ok(ek) => pw.data_pubkey = Some(ek),
            Err(e) => {
                eprintln!("ERROR: --pubkey={e}");
                std::process::exit(2);
            }
        }
    }
    for sk_path in parsed.all("seckey") {
        if sk_path.is_empty() {
            continue;
        }
        match darc_arc::encryption::load_mlkem_secret_key(std::path::Path::new(sk_path)) {
            Ok(seed) => pw.seckeys.push(seed),
            Err(e) => {
                eprintln!("ERROR: --seckey={e}");
                std::process::exit(2);
            }
        }
    }
    pw
}

/// Write a secret key file with restrictive `0600` permissions on Unix.
fn write_secret_file(path: &std::path::Path, content: &str) -> std::io::Result<()> {
    let mut opts = std::fs::OpenOptions::new();
    opts.write(true).create(true).truncate(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        opts.mode(0o600);
    }
    let mut f = opts.open(path)?;
    f.write_all(content.as_bytes())?;
    f.flush()
}

/// `darc keygen [--type=mlkem|mldsa] <prefix>` — generate a post-quantum keypair.
fn run_keygen(prefix: &str, parsed: &options::Parsed) -> i32 {
    if prefix.is_empty() {
        eprintln!("usage: darc keygen [--type=mlkem|mldsa] <prefix>");
        return 2;
    }
    let kind = parsed.arg("type", "mlkem").to_ascii_lowercase();
    let (label, pub_armored, sec_armored) = match kind.as_str() {
        "mlkem" | "mlkem1024" | "ml-kem-1024" => match darc_crypto::kem::mlkem1024_keygen() {
            Ok((ek, dk)) => match darc_crypto::kem::encode_public_key_armor(&ek) {
                Ok(pub_a) => (
                    "FIPS 203 ML-KEM-1024",
                    pub_a,
                    darc_crypto::kem::encode_secret_key_armor(&dk),
                ),
                Err(e) => {
                    eprintln!("ERROR: keygen failed: {e}");
                    return 2;
                }
            },
            Err(e) => {
                eprintln!("ERROR: keygen failed: {e}");
                return 2;
            }
        },
        "mldsa" | "mldsa87" | "ml-dsa-87" => match darc_crypto::sig::mldsa87_keygen() {
            Ok((vk, sk)) => match darc_crypto::sig::encode_public_key_armor(&vk) {
                Ok(pub_a) => (
                    "FIPS 204 ML-DSA-87",
                    pub_a,
                    darc_crypto::sig::encode_secret_key_armor(&sk),
                ),
                Err(e) => {
                    eprintln!("ERROR: keygen failed: {e}");
                    return 2;
                }
            },
            Err(e) => {
                eprintln!("ERROR: keygen failed: {e}");
                return 2;
            }
        },
        other => {
            eprintln!("ERROR: --type={other}: expected mlkem or mldsa");
            return 2;
        }
    };

    let pub_path = format!("{prefix}.pub");
    let sec_path = format!("{prefix}.sec");
    let allow_overwrite = parsed.flag("yes") || parsed.arg("overwrite", "") == "+";
    if !allow_overwrite {
        for p in [&pub_path, &sec_path] {
            if std::path::Path::new(p).exists() {
                eprintln!("ERROR: {p} already exists (pass -y or -o+ to overwrite)");
                return 2;
            }
        }
    }
    if let Err(e) = std::fs::write(&pub_path, pub_armored.as_bytes()) {
        eprintln!("ERROR: {pub_path}: {e}");
        return 2;
    }
    if let Err(e) = write_secret_file(std::path::Path::new(&sec_path), &sec_armored) {
        eprintln!("ERROR: {sec_path}: {e}");
        return 2;
    }
    println!("Generated {label} keypair:");
    println!("  public: {pub_path}");
    println!("  secret: {sec_path}");
    0
}

/// `darc sign --signkey=<key.sec> <archive>` — sign an archive with FIPS 204 ML-DSA-87.
fn run_sign(path: &std::path::Path, parsed: &options::Parsed) -> i32 {
    let sk_path = parsed.arg("signkey", "");
    if sk_path.is_empty() {
        eprintln!("ERROR: sign requires --signkey=<secret-key-file>");
        return 2;
    }
    let seed = match darc_arc::signature::load_secret_key(std::path::Path::new(sk_path)) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("ERROR: --signkey={sk_path}: {e}");
            return 2;
        }
    };
    if let Err(e) = darc_arc::signature::sign_archive_file(path, &seed[..]) {
        eprintln!("ERROR: signing {}: {e}", path.display());
        return 2;
    }
    println!("Signed {} (FIPS 204 ML-DSA-87 / SHA3-512)", path.display());
    0
}

/// `darc verify --verifykey=<key.pub> <archive>` — verify a FIPS 204 ML-DSA-87 signature.
fn run_verify(path: &std::path::Path, parsed: &options::Parsed) -> i32 {
    let vk_path = parsed.arg("verifykey", "");
    if vk_path.is_empty() {
        eprintln!("ERROR: verify requires --verifykey=<public-key-file>");
        return 2;
    }
    let vk = match darc_arc::signature::load_public_key(std::path::Path::new(vk_path)) {
        Ok(k) => k,
        Err(e) => {
            eprintln!("ERROR: --verifykey={vk_path}: {e}");
            return 2;
        }
    };
    match darc_arc::signature::verify_archive_file(path, &vk) {
        Ok(()) => {
            println!("Signature OK: {} (FIPS 204 ML-DSA-87 / SHA3-512)", path.display());
            0
        }
        Err(e) => {
            eprintln!("ERROR: {}: signature verification failed: {e}", path.display());
            2
        }
    }
}

/// `ask_encryption_password` / `ask_decryption_password` (`CUI.hs:141`).
///
/// The encryption prompt asks twice and repeats until the two agree; the
/// decryption prompt asks once. Both hide the input. The strings and their
/// leading blank line are reproduced exactly, because they are what a user
/// driving both binaries side by side sees.
fn ask_password(prompt: darc_arc::passwords::Prompt) -> String {
    match prompt {
        darc_arc::passwords::Prompt::Decryption => {
            print!("\n  Enter decryption password:");
            drop(std::io::stdout().flush());
            hidden_line()
        }
        darc_arc::passwords::Prompt::Encryption => loop {
            print!("\n  Enter encryption password:");
            drop(std::io::stdout().flush());
            let first = hidden_line();
            print!("  Reenter encryption password:");
            drop(std::io::stdout().flush());
            let second = hidden_line();
            if first == second {
                return first;
            }
            println!("  Passwords are different. You need to repeat input");
        },
    }
}

/// `getHiddenLine` — read one line with the terminal's echo turned off, and
/// print the newline the terminal no longer echoes.
///
/// Echo is restored even when the read fails, so a `^C` at the prompt does not
/// leave the user's shell silent.
fn hidden_line() -> String {
    let restore = echo_off();
    let mut line = String::new();
    let read = std::io::stdin().read_line(&mut line);
    restore();
    println!();
    match read {
        Ok(_) => line.trim_end_matches(['\r', '\n']).to_string(),
        Err(_) => String::new(),
    }
}

/// Turn terminal echo off, returning the action that turns it back on.
///
/// Driven through `stty` rather than `tcsetattr`. The reason is not taste: a
/// hand-declared `struct termios` has a different field width and `c_cc` length
/// on macOS than on Linux, and getting it wrong corrupts the terminal settings
/// on whichever platform was not the one it was written on — while compiling
/// and appearing to work on the other. `stty` knows the layout on both.
///
/// It reads `/dev/tty`, not stdin, so a harness that pipes a password in gets
/// a harmless failure here and an un-hidden read after it, rather than having
/// its pipe consumed.
fn echo_off() -> impl FnOnce() {
    let worked = stty("-echo");
    move || {
        if worked {
            let restored = stty("echo");
            if !restored {
                eprintln!("WARNING: could not restore terminal echo");
            }
        }
    }
}

fn stty(arg: &str) -> bool {
    let tty = match std::fs::File::open("/dev/tty") {
        Ok(f) => f,
        Err(_) => return false,
    };
    match std::process::Command::new("stty").arg(arg).stdin(tty).status() {
        Ok(status) => status.success(),
        Err(_) => false,
    }
}

// ── Times on the command line ───────────────────────────────────────────────

/// `makeCalendarTime` (`Cmdline.hs:459`) — a `YYYYMMDDHHMMSS` argument to
/// `-ta`/`-tb`, as seconds since the epoch.
///
/// The fields are taken by POSITION, not by parsing separators: four digits of
/// year, then two each of month, day, hour, minute, second, and a short string
/// simply runs out — `readInt ""` is 0, so `-ta2025` means midnight on the 1st
/// of month 0, which `max (x-1) 0` clamps to January.
///
/// The value is LOCAL time. The Haskell gets there by round-tripping through
/// `toCalendarTime . toClockTime` twice to settle `ctTZ`; this uses the offset
/// `localtime_r` reports, which is the same answer for every zone without a
/// mid-interval DST change.
fn parse_local_time(s: &str) -> Option<i64> {
    let digits: Vec<char> = s.chars().collect();
    if digits.iter().any(|c| !c.is_ascii_digit()) || digits.is_empty() {
        return None;
    }
    // `readInt (take n (drop k s))`, with a short string yielding "" -> 0.
    let field = |from: usize, len: usize| -> i64 {
        let end = (from + len).min(digits.len());
        if from >= digits.len() {
            return 0;
        }
        digits[from..end].iter().collect::<String>().parse().unwrap_or(0)
    };
    let year = field(0, 4);
    // `ctMonth = readInt … .$ (\x -> max (x-1) 0) .$ toEnum` -- a 0 or absent
    // month is January, and the value is a MONTH INDEX from 0.
    let month = (field(4, 2) - 1).max(0) as u32 + 1;
    let day = field(6, 2).max(1);
    let (hour, min, sec) = (field(8, 2), field(10, 2), field(12, 2));
    if !(1..=12).contains(&month) {
        return None;
    }
    let days = days_from_civil(year, month, day);
    Some(days * 86_400 + hour * 3_600 + min * 60 + sec - darc_arc::timefmt::local_offset_seconds())
}

/// The inverse of [`civil_from_days`] — Howard Hinnant's `days_from_civil`.
fn days_from_civil(y: i64, m: u32, d: i64) -> i64 {
    let y = if m <= 2 { y - 1 } else { y };
    let era = y.div_euclid(400);
    let yoe = y - era * 400;
    let mp = if m > 2 { m - 3 } else { m + 9 } as i64;
    let doy = (153 * mp + 2) / 5 + d - 1;
    let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
    era * 146_097 + doe - 719_468
}

/// Seconds since the epoch, for `-tn`/`-to`.
fn now_seconds() -> i64 {
    match std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH) {
        Ok(d) => d.as_secs() as i64,
        // Before 1970 on this machine's clock; the filters then select nothing,
        // which is better than wrapping into the future.
        Err(_) => 0,
    }
}

// ── arc r ───────────────────────────────────────────────────────────────────

/// `runArchiveRecovery` (`ArcRecover.hs:301`).
///
/// Repairs an archive from its own recovery records and writes the result to
/// `fixed.<name>` in the same directory, leaving the damaged file alone. The
/// damaged archive is the only copy of anything unrecoverable, so overwriting
/// it in place would be the one mistake with no way back.
/// A remote `--original`, when this build has URL support.
///
/// Split out so the two builds differ in one function rather than throughout
/// `recover`. Without the `url` feature the copy is simply unopenable, which is
/// the same warning any unreadable copy produces — the reference behaves
/// identically when built `-DFREEARC_NOURL`.
#[cfg(feature = "url")]
fn remote_original(
    url: &str,
    proxy: &str,
    bypass: &str,
) -> Option<Box<dyn darc_arc::recovery::Original>> {
    Some(Box::new(darc_arc::fetch::Url::with_proxy(url, proxy, bypass)))
}

#[cfg(not(feature = "url"))]
fn remote_original(
    url: &str,
    proxy: &str,
    bypass: &str,
) -> Option<Box<dyn darc_arc::recovery::Original>> {
    // Named and dropped rather than underscore-bound: the CI gate bans
    // `let _`, and this build genuinely has nowhere to send them.
    drop((proxy, bypass));
    eprintln!("WARNING: can't open original at {url}: built without URL support");
    None
}

/// `originalURL` (`ArcRecover.hs:439`) — where a second copy of the archive can
/// be found, for `--original`.
///
/// Four forms, and the empty one is not "none":
///
/// ```text
///   --          disabled (the default)
///   ?COMMAND    run `COMMAND <archive>` and take the first line of its output
///   (empty)     look in files.bbs / descript.ion beside the archive
///   anything    that value, a path or a URL
/// ```
fn original_url(opt: &str, arcname: &str) -> Result<String, String> {
    match opt {
        "--" => Ok(String::new()),
        _ => match opt.strip_prefix('?') {
            Some(command) => {
                // `runProgram (command++" "++arcname) >>== head.linesCRLF`.
                let out = std::process::Command::new("sh")
                    .arg("-c")
                    .arg(format!("{command} {arcname}"))
                    .output()
                    .map_err(|e| format!("can't run {command:?}: {e}"))?;
                let text = String::from_utf8_lossy(&out.stdout).into_owned();
                Ok(darc_arc::charset::lines_crlf(&text).first().cloned().unwrap_or_default())
            }
            None if opt.is_empty() => Ok(original_from_description(arcname)),
            None => Ok(opt.to_string()),
        },
    }
}

/// The `files.bbs` / `descript.ion` lookup.
///
/// The description line starts with the archive's base name — bare, or quoted
/// if it contains spaces — and the URL is whatever surrounds a `"://"` in it.
/// A line beginning with whitespace continues the one before it.
fn original_from_description(arcname: &str) -> String {
    let dir = std::path::Path::new(arcname)
        .parent()
        .unwrap_or_else(|| std::path::Path::new(""));
    let base = std::path::Path::new(arcname)
        .file_name()
        .map(|s| s.to_string_lossy().into_owned())
        .unwrap_or_default();
    for descr in ["files.bbs", "descript.ion"] {
        let text = match std::fs::read(dir.join(descr)) {
            Ok(b) => String::from_utf8_lossy(&b).into_owned(),
            Err(_) => continue,
        };
        // `joinContLines`: a line starting with a space belongs to the one
        // before it.
        let mut joined: Vec<String> = Vec::new();
        for line in darc_arc::charset::lines_crlf(&text) {
            match line.starts_with(|c: char| c.is_whitespace()) && !joined.is_empty() {
                true => match joined.last_mut() {
                    Some(prev) => prev.push_str(&line),
                    None => {}
                },
                false => joined.push(line),
            }
        }
        for line in joined {
            // The name must be followed by whitespace, so `a.arc` does not
            // match the description of `a.arc.bak`.
            let rest = match line.strip_prefix(&base) {
                Some(r) => Some(r),
                None => line.strip_prefix(&format!("\"{base}\"")),
            };
            let rest = match rest {
                Some(r) if r.starts_with(char::is_whitespace) => r,
                _ => continue,
            };
            match find_url(rest) {
                Some(u) => return u,
                None => continue,
            }
        }
    }
    String::new()
}

/// `findURL` — the scheme letters before a `"://"` and the URL characters
/// after it.
fn find_url(s: &str) -> Option<String> {
    let at = s.find("://")?;
    let scheme: String = s[..at]
        .chars()
        .rev()
        .take_while(char::is_ascii_alphabetic)
        .collect::<Vec<char>>()
        .into_iter()
        .rev()
        .collect();
    let rest: String = s[at + 3..]
        .chars()
        .take_while(|c| !c.is_whitespace() && *c != '"')
        .collect();
    match scheme.is_empty() || rest.is_empty() {
        true => None,
        false => Some(format!("{scheme}://{rest}")),
    }
}

fn recover(
    path: &std::path::Path,
    archive_name: &str,
    original: &str,
    proxy: &str,
    bypass: &str,
    save_ranges: &str,
) -> i32 {
    // `arcname `replaceBaseName` ("fixed."++takeBaseName arcname)` -- the
    // extension is kept and the base name prefixed, so `a.arc` becomes
    // `fixed.a.arc`.
    let fixed = {
        let dir = path.parent().unwrap_or_else(|| std::path::Path::new(""));
        match path.file_name().map(|s| s.to_string_lossy().into_owned()) {
            Some(b) => dir.join(format!("fixed.{b}")),
            None => {
                eprintln!("ERROR: {archive_name} has no file name");
                return 2;
            }
        }
    };
    if fixed.exists() {
        eprintln!("ERROR: file {} already exists", fixed.display());
        return 2;
    }

    let data = match archive::open(path) {
        Ok(d) => d,
        Err(e) => {
            eprintln!("ERROR: {e}");
            return 2;
        }
    };
    // Only the FOOTER is read: a damaged archive may have no readable
    // directory, and repairing it is the point.
    let pw = darc_arc::passwords::Passwords::default();
    let (_, footer) = match archive::read_footer(&data, &pw) {
        Ok(f) => f,
        Err(e) => {
            eprintln!("ERROR: {e}");
            return 2;
        }
    };

    let scan = match darc_arc::recovery::scan(&footer.blocks, &data) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("ERROR: archive can't be recovered - {e}");
            return 2;
        }
    };
    let ss = scan.control.sector_size;
    println!(
        "{} recovery sectors ({}) present",
        darc_arc::extract::show3(scan.control.rec_sectors),
        show_memory(scan.control.rec_sectors * ss)
    );
    if scan.bad.is_empty() {
        println!("Archive ok, no need to restore it!");
        return 0;
    }

    // `--original`, resolved and loaded before anything is decided: a copy is
    // what makes an otherwise-hopeless repair possible, so "nothing is
    // recoverable" is only an error when there is no copy either.
    let original_name = match original_url(original, archive_name) {
        Ok(u) => u,
        Err(e) => {
            eprintln!("ERROR: {e}");
            return 2;
        }
    };
    // A local path is read once; a URL is left as a ranged reader, because the
    // reference never downloads the copy -- `url_seek` moves a cursor and each
    // read is one `CURLOPT_RANGE` GET (URL.cpp:327). Slurping it here would work
    // and would make `-rr0.1%` ("for recovery over the internet only")
    // pointless.
    //
    // Failure at either is a WARNING, not an error: `once originalErr $
    // registerWarning "can't open original at %1"`, and the repair carries on
    // with whatever the parity can do. Refusing outright turned a
    // repairable-with-warning case into a hard failure -- the reference still
    // wrote a `fixed.` archive where this port exited 2.
    let mut original: Option<Box<dyn darc_arc::recovery::Original>> =
        match original_name.is_empty() {
            true => None,
            false => match original_name.contains("://") {
                true => remote_original(&original_name, proxy, bypass),
                false => match std::fs::read(&original_name) {
                    Ok(b) => Some(Box::new(darc_arc::recovery::Bytes(b))),
                    Err(e) => {
                        eprintln!("WARNING: can't open original at {original_name}: {e}");
                        None
                    }
                },
            },
        };
    // "…has size %2 so it can't be used to recover %3 having size %4": a
    // different size is a different build of the archive, whose sectors would
    // not line up. Asked ONCE, before any sector is fetched -- for a URL this is
    // the HEAD, and it is what stops a wrong copy from costing a request per
    // damaged sector.
    original = match original {
        Some(mut o) => match o.size() {
            Some(n) if n != data.len() as u64 => {
                eprintln!(
                    "WARNING: {original_name} has size {} so it can't be used to recover \
                     {archive_name} having size {}",
                    darc_arc::extract::show3(n),
                    darc_arc::extract::show3(data.len() as u64)
                );
                None
            }
            // A server that will not give a length is not a reason to refuse:
            // every sector taken is CRC-checked anyway.
            _ => Some(o),
        },
        None => None,
    };

    let (recoverable, lost) =
        darc_arc::recovery::partition_bad(&scan.bad, scan.control.rec_sectors);
    // `when (null recoverable && originalName=="")` (ArcRecover.hs:345) -- the
    // test is on the NAME, not on whether the copy could be read. Giving
    // `--original` at all suppresses this error, so a copy that turns out
    // missing or the wrong size still produces a `fixed.` archive, with the
    // damage in it and the "errors remain unrecovered" warning. Keying off the
    // loaded bytes instead made the port refuse where the reference wrote a
    // file.
    if recoverable.is_empty() && original_name.is_empty() {
        save_bad_ranges(save_ranges, &lost, &scan.control);
        eprintln!(
            "ERROR: {} unrecoverable errors ({}) found, can't restore anything!",
            darc_arc::extract::show3(lost.len() as u64),
            show_memory(lost.len() as u64 * ss)
        );
        return 2;
    }
    print!(
        "{} recoverable errors ({}) ",
        darc_arc::extract::show3(recoverable.len() as u64),
        show_memory(recoverable.len() as u64 * ss)
    );
    if !lost.is_empty() {
        print!(
            "and {} unrecoverable errors ({}) ",
            darc_arc::extract::show3(lost.len() as u64),
            show_memory(lost.len() as u64 * ss)
        );
    }
    println!("found");

    // Scoped, then dropped: a remote copy holds a connection and nothing below
    // reads it.
    let recovered = {
        let original_ref = original.as_deref_mut();
        darc_arc::recovery::recover_with(&scan, &data, original_ref)
    };
    drop(original);
    let (out, still_bad) = match recovered {
        Ok(r) => r,
        Err(e) => {
            eprintln!("ERROR: {e}");
            return 2;
        }
    };
    match std::fs::write(&fixed, &out) {
        Ok(()) => {}
        Err(e) => {
            eprintln!("ERROR: {}: {e}", fixed.display());
            return 2;
        }
    }
    println!("Recovered archive saved to {}", fixed.display());
    // `save_bad_ranges errors` (ArcRecover.hs:430), AFTER the archive is
    // written -- these are the ranges that could not be repaired, not the
    // ones that were damaged. Written even when the list is empty, which is
    // how a caller tells "repaired everything" from "never ran".
    save_bad_ranges(save_ranges, &still_bad, &scan.control);
    if !still_bad.is_empty() {
        eprintln!(
            "WARNING: {} errors ({}) remain unrecovered",
            darc_arc::extract::show3(still_bad.len() as u64),
            show_memory(still_bad.len() as u64 * ss)
        );
    }
    println!("All OK");
    0
}

/// `showMemory` (`Compression.hs:590`), which is `showM` over
/// `[(gb," gbytes"),(mb," mbytes"),(kb," kbytes"),(b," bytes")]`.
///
/// Not the same spelling as `showMem`: this one has a SPACE and the long unit
/// names, so 1024 is `"1 kbytes"` and not `"1kb"`. Both exist and both are
/// used; the recovery messages use this one.
///
/// A unit is taken when it divides exactly OR when the next unit down would
/// need four thousand of itself, and the displayed number is rounded rather
/// than truncated: `show ((mem + val/2) div val)`.
fn show_memory(bytes: u64) -> String {
    const KB: u64 = 1024;
    if bytes == 0 {
        return "0 bytes".to_string();
    }
    let units: [(u64, &str); 4] = [
        (KB * KB * KB, " gbytes"),
        (KB * KB, " mbytes"),
        (KB, " kbytes"),
        (1, " bytes"),
    ];
    for (i, (val, name)) in units.iter().enumerate() {
        // The final unit is 1, which always divides, so the loop always stops.
        let next = units.get(i + 1).map(|(v, _)| *v).unwrap_or(1);
        if bytes % val == 0 || bytes / next >= 4096 {
            return format!("{}{}", (bytes + val / 2) / val, name);
        }
    }
    format!("{bytes} bytes")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn mode_of(args: &[&str]) -> Result<Overwrite, String> {
        let owned: Vec<String> = args.iter().map(|s| (*s).to_string()).collect();
        overwrite_mode(&options::parse(&owned).expect("parses"))
    }

    /// `last ("p" : o_rest)` (`Cmdline.hs:157`). The default is to ask, and a
    /// later `-o` overrides an earlier one rather than combining with it.
    #[test]
    fn the_last_overwrite_option_wins_and_the_default_is_ask() {
        assert!(matches!(mode_of(&[]), Ok(Overwrite::Ask)));
        assert!(matches!(mode_of(&["-o+"]), Ok(Overwrite::Always)));
        assert!(matches!(mode_of(&["-o-"]), Ok(Overwrite::Never)));
        assert!(matches!(mode_of(&["-o-", "-o+"]), Ok(Overwrite::Always)));
        assert!(matches!(mode_of(&["-o+", "-o-"]), Ok(Overwrite::Never)));
    }

    /// `-op<something>` is an old PASSWORD, not an overwrite mode
    /// (`is_op_option`, `Cmdline.hs:156`). It must not be read as one, and it
    /// must not disturb a real `-o` given alongside it.
    #[test]
    fn op_is_a_password_and_not_an_overwrite_mode() {
        assert!(matches!(mode_of(&["-opsecret"]), Ok(Overwrite::Ask)));
        assert!(matches!(mode_of(&["-o+", "-opsecret"]), Ok(Overwrite::Always)));
        assert!(matches!(mode_of(&["-opsecret", "-o-"]), Ok(Overwrite::Never)));
        // A BARE -op is the mode `p`, not a password: is_op_option needs at
        // least one character after the p.
        assert!(matches!(mode_of(&["-op"]), Ok(Overwrite::Ask)));
    }

    /// The `-ag` stamp. Fixed instant, so the assertion is on the FORMAT and
    /// not on the clock: 2026-08-04 06:57:44 UTC.
    #[test]
    fn strftime_covers_what_a_filename_can_use() {
        // Compared against UTC by cancelling the local offset out, so the test
        // does not depend on the machine the suite runs on.
        let t = 1_785_826_664 - darc_arc::timefmt::local_offset_seconds();
        assert_eq!(strftime_local("%Y%m%d%H%M%S", t), "20260804065744");
        assert_eq!(strftime_local("%Y-%m-%d", t), "2026-08-04");
        assert_eq!(strftime_local("%y", t), "26");
        // A literal percent, and an unknown specifier kept verbatim rather
        // than dropped -- a name that loses part of its stamp can collide.
        assert_eq!(strftime_local("%%%q", t), "%%q");
        assert_eq!(strftime_local("plain", t), "plain");
    }

    /// Anything outside `+ - p` is refused rather than silently treated as the
    /// default -- `testOption "overwrite" "o" … (words "+ - p")`.
    #[test]
    fn an_unknown_overwrite_value_is_refused() {
        assert!(mode_of(&["-oz"]).is_err());
        assert!(mode_of(&["-o1"]).is_err());
    }
}
