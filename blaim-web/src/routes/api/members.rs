use askama::Template;
use axum::{
    extract::State,
    http::StatusCode,
    response::{AppendHeaders, Html, IntoResponse},
};
use reqwest::header;
use serde::Serialize;
use tower_sessions::Session;

use crate::{session::BlaimSession, AppState, BlaimError};

use blaim_db::{JsSafeMember, Member, MemberOwner, Owner};

#[derive(Template)]
#[template(
    source = r#"{% import "macros.html" as macros %}{% call macros::show_owner(Some(Owner::Member(MemberOwner::Resolved(member.clone())))) %}"#,
    ext = "html"
)]
struct MemberLabelTemplate<'a> {
    member: &'a Member,
}

#[derive(Serialize)]
struct MemberOption {
    data: JsSafeMember,
    #[serde(rename = "labelHtml")]
    label_html: String,
}

#[derive(Template)]
#[template(path = "members.js", escape = "none")]
struct MembersTemplate {
    member_options: Vec<MemberOption>,
}

#[axum::debug_handler]
pub async fn list_members(
    session: Session,
    State(state): State<AppState>,
) -> Result<impl IntoResponse, BlaimError> {
    let Some(BlaimSession::Authenticated { .. }) = session.get("session").await.ok().flatten()
    else {
        return Ok((StatusCode::FORBIDDEN, Html("Invalid session.")).into_response());
    };

    let members = blaim_db::get_all_cached_members(&mut *state.pool.acquire().await?).await?;
    let member_options = members
        .iter()
        .map(|member| {
            Ok::<_, askama::Error>(MemberOption {
                data: member.to_js_safe(),
                label_html: MemberLabelTemplate { member }.render()?,
            })
        })
        .collect::<Result<Vec<_>, _>>()?;

    let rendered = MembersTemplate { member_options }.render()?;

    Ok((
        StatusCode::OK,
        AppendHeaders([(header::CONTENT_TYPE, "text/javascript; charset=utf-8")]),
        rendered,
    )
        .into_response())
}

#[cfg(test)]
mod tests {
    use super::*;

    const SCRIPT_PAYLOAD: &str = "<script>alert(1)</script>";

    fn malicious_member() -> Member {
        Member {
            id: 1,
            nick: Some(SCRIPT_PAYLOAD.to_owned()),
            username: format!("\"onmouseover=\"alert(1){SCRIPT_PAYLOAD}"),
            avatar: None,
        }
    }

    #[test]
    fn member_label_escapes_nickname_and_username() {
        let member = malicious_member();
        let label_html = MemberLabelTemplate { member: &member }.render().unwrap();

        assert!(!label_html.contains("<script>"), "{label_html}");
        assert!(!label_html.contains("\"onmouseover"), "{label_html}");
        assert!(label_html.contains("&#60;script&#62;"), "{label_html}");
    }

    #[test]
    fn members_js_contains_no_raw_markup() {
        let member = malicious_member();
        let member_options = vec![MemberOption {
            data: member.to_js_safe(),
            label_html: MemberLabelTemplate { member: &member }.render().unwrap(),
        }];
        let rendered = MembersTemplate { member_options }.render().unwrap();

        assert!(!rendered.contains('<'), "{rendered}");
        assert!(!rendered.contains('`'), "{rendered}");
    }
}
