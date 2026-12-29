use std::io::{ErrorKind, Write, stderr, stdout};
use std::path::PathBuf;

use assumls::{definition_report, references_report, run_lint, run_stdio};
use clap::{ArgAction, Args, Parser, Subcommand};
use tracing::{error, info};
use tracing_subscriber::{EnvFilter, fmt};

/// Instructions for people and AI agents on managing assumptions; `--help` must show them.
const INSTRUCTIONS: &str = "\
Managing assumptions is of the highest importance in building a system,
and programming languages by themselves cannot express them adequately.
Use AssumLS whenever code in one place relies on something that another
place must keep true.

Document every *shared* assumption in ASSUM.md of the deepest directory
containing all its uses: write `# assumption_name` followed by lines of
explanation to define it.
Reference it using `@ASSUME:<assumption_name>` in code comments.
`assumls check .` verifies.

Before changing code tagged `@ASSUME:<assumption_name>`, read what it assumes:
`assumls definition <assumption_name>`.
Before changing an assumption, find all code relying on it:
`assumls references <assumption_name>`.

Resources: `check`, `definition` and `references` each read all files under
the root once, except hidden and ignored ones, with `fd` and `rg` on several
CPU cores, e.g. 0.5 s of CPU for a repository with 43 tagged files.
`lsp` does the same at its start and whenever a file is saved or closed,
and is idle otherwise.
Memory: a few MB. Nothing is written to disk.";

#[derive(Parser)]
#[command(
    name = "assumls",
    version,
    about = "Assumption language server and checker",
    long_about = INSTRUCTIONS,
    propagate_version = true
)]
struct Cli {
    #[arg(short, long, action = ArgAction::Count, global = true, help = "Increase log verbosity")]
    verbose: u8,
    #[arg(
        long,
        global = true,
        value_name = "PATH",
        help = "Workspace root override"
    )]
    root: Option<PathBuf>,
    #[command(subcommand)]
    command: Command,
}

#[derive(Subcommand)]
enum Command {
    /// Run the language server.
    Lsp,
    /// Run a one-off static check.
    Check {
        #[arg(
            value_name = "PATH",
            help = "Directory to check, with all files below it; by default the current one"
        )]
        path: Option<PathBuf>,
    },
    /// Print where an assumption is defined and its explanation.
    Definition(Lookup),
    /// Print every code comment that references an assumption.
    References(Lookup),
}

#[derive(Args)]
struct Lookup {
    #[arg(help = "Assumption name, without `@ASSUME:`")]
    name: String,
    #[arg(
        default_value = ".",
        help = "File: look up the definition that applies there. Directory: also those below it. The search covers the whole Git repository around PATH, or --root, except hidden and ignored files"
    )]
    path: PathBuf,
}

fn init_tracing(verbose: u8) {
    let filter = EnvFilter::try_from_default_env().unwrap_or_else(|_| {
        let level = match verbose {
            0 => "warn",
            1 => "info",
            2 => "debug",
            _ => "trace",
        };
        EnvFilter::new(level)
    });
    match fmt()
        .with_env_filter(filter.clone())
        .with_ansi(false)
        .with_writer(stderr)
        .try_init()
    {
        Ok(_) => info!(filter = %filter, verbose, "tracing initialized"),
        Err(err) => eprintln!("assumls tracing init failed ({filter}): {err}"),
    }
}

#[tokio::main(flavor = "current_thread")]
async fn main() {
    let cli = Cli::parse();
    init_tracing(cli.verbose);
    let root_override = cli.root;
    match cli.command {
        Command::Lsp => {
            if let Err(err) = run_stdio(root_override.clone()).await {
                error!(error = %err, "AssumLS LSP failed");
                std::process::exit(1);
            }
        }
        Command::Check { path } => {
            let root = path
                .or(root_override)
                .unwrap_or_else(|| std::env::current_dir().unwrap_or_else(|_| PathBuf::from(".")));
            let (report, code) = match run_lint(root).await {
                Ok((report, code)) => (Ok(report), code),
                Err(err) => (Err(err), 1),
            };
            print_report(report);
            std::process::exit(code);
        }
        Command::Definition(Lookup { name, path }) => {
            print_report(definition_report(&name, &path, root_override).await)
        }
        Command::References(Lookup { name, path }) => {
            print_report(references_report(&name, &path, root_override).await)
        }
    }
}

fn print_report(report: anyhow::Result<String>) {
    let printed = report.and_then(|text| match stdout().write_all(text.as_bytes()) {
        Err(err) if err.kind() != ErrorKind::BrokenPipe => Err(err.into()),
        _ => Ok(()),
    });
    if let Err(err) = printed {
        eprintln!("error: {err:#}");
        std::process::exit(1);
    }
}
