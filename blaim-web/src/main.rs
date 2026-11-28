use axum::{
    Router,
    http::StatusCode,
    response::IntoResponse,
    routing::{get, post},
};
use color_eyre::eyre::Context;
use sqlx::PgPool;
use tower_http::{services::ServeDir, trace::TraceLayer};
use tower_sessions::cookie::SameSite;

use crate::routes::{authorize, borrow_item, directory, give_item, home, query_item, query_item_search, user, user_search, };

mod routes;
mod session;
mod templates;

#[derive(Clone)]
pub struct AppState {
    pool: PgPool,
}

#[tokio::main]
async fn main() -> color_eyre::Result<()> {
    let max_log_level = if cfg!(debug_assertions) {
        tracing::Level::DEBUG
    } else {
        tracing::Level::INFO
    };
    tracing_subscriber::fmt()
        .with_max_level(max_log_level)
        .init();

    let db_url = std::env::var("DATABASE_URL").wrap_err("DATABASE_URL not set")?;

    let pool = sqlx::Pool::connect_lazy(&db_url).wrap_err("Failed to connect to DB")?;

    let storage = tower_sessions_sqlx_store::PostgresStore::new(pool.clone());
    storage.migrate().await?;

    // build our application with a single route
    let app = Router::new()
        .route("/", get(home))
        .route("/item/{:name}", get(query_item_search))
        .route(
            "/item/{:name}/{:id}",
            get(|session, state, path, uri| query_item(None, session, state, path, uri)),
        )
        .route("/borrow/{:item}", post(borrow_item))
        .route("/authorize", get(authorize))
        .route("/give/{:item}", post(give_item))
        .route("/directory", get(directory))
        .route("/user/{:_username}/{:user_id}", get(user))
        .route("/user/{:username}", get(user_search))
        .nest(
            "/api",
            Router::new()
                .route("/members", get(routes::api::list_members))
                .route("/items", get(routes::api::list_items)),
        )
        .nest_service("/pkg", ServeDir::new("pkg"))
        .layer(TraceLayer::new_for_http())
        .layer(tower_sessions::SessionManagerLayer::new(storage).with_same_site(SameSite::Lax))
        .with_state(AppState { pool });

    // run our app with hyper, listening globally on port 3000
    let listener = tokio::net::TcpListener::bind("0.0.0.0:8080").await.unwrap();
    println!("Serving at 0.0.0.0:8080");
    axum::serve(listener, app).await.unwrap();
    println!("Bye!");

    Ok(())
}

#[derive(Debug)]
struct BlaimError(color_eyre::eyre::ErrReport);

impl<E> From<E> for BlaimError
where
    E: Into<color_eyre::eyre::ErrReport>,
{
    fn from(value: E) -> Self {
        BlaimError(value.into())
    }
}

impl IntoResponse for BlaimError {
    fn into_response(self) -> axum::response::Response {
        tracing::error!("{:?}", self.0);
        (StatusCode::INTERNAL_SERVER_ERROR, format!("{:#}", self.0)).into_response()
    }
}
