//! A language server for DaLe theory and problem files (`.dale`): diagnostics of all phases of
//! the front end, go to definition, find references and hover. See [`server`] for how documents
//! are analyzed.

pub mod server;
pub mod text;

use lsp_server::{Connection, Message};

pub use server::{Server, capabilities};

/// Runs the server on an initialized connection until the client shuts it down.
pub fn run(conn: &Connection) -> Result<(), Box<dyn std::error::Error + Send + Sync>> {
    let mut server = Server::new();
    for msg in &conn.receiver {
        if let Message::Request(req) = &msg
            && conn.handle_shutdown(req)?
        {
            return Ok(());
        }
        for out in server.handle(msg) {
            conn.sender.send(out)?;
        }
        // Analyze once the client has nothing more queued.
        if conn.receiver.is_empty() {
            for out in server.flush() {
                conn.sender.send(out)?;
            }
        }
    }
    Ok(())
}
