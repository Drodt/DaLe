//! `dale-lsp`: the DaLe language server, speaking the Language Server Protocol over stdin and
//! stdout.

use lsp_server::Connection;

fn main() -> Result<(), Box<dyn std::error::Error + Send + Sync>> {
    if std::env::args().any(|a| a == "--version") {
        println!("dale-lsp {}", env!("CARGO_PKG_VERSION"));
        return Ok(());
    }
    let (conn, io) = Connection::stdio();
    let caps = serde_json::to_value(dale_lsp::capabilities())?;
    conn.initialize(serde_json::json!(caps))?;
    dale_lsp::run(&conn)?;
    drop(conn);
    io.join()?;
    Ok(())
}
