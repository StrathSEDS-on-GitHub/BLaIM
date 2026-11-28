use askama::Template;
use axum::{
    extract::State,
    http::StatusCode,
    response::{AppendHeaders, IntoResponse},
};
use reqwest::header;

use crate::{AppState, BlaimError};

use blaim_db::Item;

#[derive(Template)]
#[template(path = "items.js", escape = "none")]
pub struct ItemsTemplate {
    pub all_items: Vec<Item>,
}

#[axum::debug_handler]
pub async fn list_items(State(state): State<AppState>) -> Result<impl IntoResponse, BlaimError> {
    let rendered = ItemsTemplate {
        all_items: blaim_db::get_all_items(&mut *state.pool.acquire().await?).await?,
    }
    .render()?;

    Ok((
        StatusCode::OK,
        AppendHeaders([(header::CONTENT_TYPE, "text/javascript; charset=utf-8")]),
        (rendered),
    )
        .into_response())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn items_js_contains_no_raw_markup() {
        let all_items = vec![Item {
            id: 1,
            name: "<script>alert(1)</script>`${alert(2)}`'".to_owned(),
            strid: "<img src=x onerror=alert(3)>".to_owned(),
        }];
        let rendered = ItemsTemplate {
            all_items: all_items.clone(),
        }
        .render()
        .unwrap();

        assert!(!rendered.contains('<'), "{rendered}");
        let items_json = rendered
            .split_once("const ITEMS = ")
            .and_then(|(_, rest)| rest.split_once(".map("))
            .map(|(json, _)| json)
            .unwrap();
        let parsed: Vec<Item> = serde_json::from_str(items_json).unwrap();
        assert_eq!(parsed, all_items);
    }
}
