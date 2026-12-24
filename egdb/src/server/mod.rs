//! A thin HTTP wrapper over a minimal subset of the public API: JSON in,
//! JSON out, 17 endpoints, no business logic. Behind the `server` cargo feature.
//!
//! An embedder opens a [`Store`], registers any write middleware, then builds
//! a router with [`router`] or serves it with [`serve`]. The store is not
//! `Sync`, so it lives behind an `Arc<Mutex<..>>` and every call runs in
//! `tokio::task::spawn_blocking`.

mod dto;
mod error;

use std::collections::HashMap;
use std::net::SocketAddr;
use std::sync::{Arc, Mutex};

use axum::extract::State;
use axum::http::header::AUTHORIZATION;
use axum::http::StatusCode;
use axum::response::Response;
use axum::routing::{get, post};
use axum::{middleware, Json, Router};
use serde::Deserialize;
use serde_json::json;
use tokio::net::TcpListener;

use crate::error::Result;
use crate::store::Store;
use crate::types::{BranchId, Direction, ParentRef, Seq, WriteBatch};
use crate::{
    Change, Filter, FindOptions, Follow, HistoryCursor, LinkHistoryFilter, LogFilter, LogKind, ProveOptions,
    ValueHistoryFilter, WalkOptions,
};
use dto::query::{
    node_predicate, FilterDto, FindDto, FindOptionsDto, FollowDto, ProveDto, ProveOptionsDto,
    WalkDto, WalkOptionsDto,
};
use dto::{
    link_groups_to_dto, parse_branch, value_from_json, value_map_to_json, value_to_json, BranchInfoDto,
    DirectionDto, EventRefDto, LinkGroupDto, ParentRefDto, UndoOutcomeDto, WriteBatchDto,
    WriteResultDto,
};
use error::{ApiError, ApiJson};

/// A store shared across request tasks.
pub type SharedStore = Arc<Mutex<Store>>;

/// Server configuration.
#[derive(Clone, Debug, Default)]
pub struct Config {
    /// When set, every request (except `/health`) must carry
    /// `Authorization: Bearer <token>`.
    pub token: Option<String>,
}

#[derive(Clone)]
struct AppState {
    store: SharedStore,
    token: Option<String>,
    /// Bumped after every call that may add events: `/log` held open (`wait`) wakes on it.
    written: Arc<tokio::sync::watch::Sender<u64>>,
}

impl AppState {
    fn wrote(&self) {
        self.written.send_modify(|n| *n += 1);
    }
}

/// Build the router for a store. The store is wrapped in an `Arc<Mutex<..>>`.
pub fn router(store: Store, config: Config) -> Router {
    router_with(Arc::new(Mutex::new(store)), config)
}

/// Build the router for an already shared store, so an embedder can keep a
/// handle to it (middleware is meant to be registered on the store first).
pub fn router_with(store: SharedStore, config: Config) -> Router {
    let state = AppState {
        store,
        token: config.token,
        written: Arc::new(tokio::sync::watch::channel(0).0),
    };
    let protected = Router::new()
        .route("/write", post(write))
        .route("/undo", post(undo))
        .route("/values", post(values))
        .route("/log", post(log))
        .route("/value_history", post(value_history))
        .route("/link_history", post(link_history))
        .route("/links", post(links))
        .route("/find", post(find))
        .route("/walk", post(walk))
        .route("/prove", post(prove))
        .route("/branches", get(branches))
        .route("/create_branch", post(create_branch))
        .route("/fork", post(fork))
        .route("/merge", post(merge))
        .route("/set_parents", post(set_parents))
        .route("/archive_branch", post(archive_branch))
        .layer(middleware::from_fn_with_state(state.clone(), auth));
    Router::new()
        .route("/health", get(health))
        .merge(protected)
        .with_state(state)
}

/// Bind a listener on `addr` (for example `127.0.0.1:0` for a free port).
pub async fn bind(addr: SocketAddr) -> std::io::Result<TcpListener> {
    TcpListener::bind(addr).await
}

/// Serve the API on `listener` until the process gets Ctrl+C.
pub async fn serve(store: Store, listener: TcpListener, config: Config) -> std::io::Result<()> {
    axum::serve(listener, router(store, config))
        .with_graceful_shutdown(shutdown_signal())
        .await
}

async fn shutdown_signal() {
    let _ = tokio::signal::ctrl_c().await;
}

/// Run a blocking store call off the async runtime, mapping errors.
async fn on_store<F, T>(state: &AppState, f: F) -> std::result::Result<T, ApiError>
where
    F: FnOnce(&mut Store) -> Result<T> + Send + 'static,
    T: Send + 'static,
{
    let store = state.store.clone();
    let joined = tokio::task::spawn_blocking(move || {
        // A panic inside a store call poisons the mutex. Recover: the store's
        // own transaction has already rolled back on unwind, so the data is
        // consistent and later requests can go on.
        let mut guard = store.lock().unwrap_or_else(|e| e.into_inner());
        f(&mut guard)
    })
    .await;
    match joined {
        Ok(result) => result.map_err(ApiError::from),
        Err(e) => Err(ApiError(
            StatusCode::INTERNAL_SERVER_ERROR,
            "internal",
            e.to_string(),
        )),
    }
}

/// Reject a request that lacks the configured bearer token.
async fn auth(
    State(state): State<AppState>,
    req: axum::extract::Request,
    next: middleware::Next,
) -> std::result::Result<Response, ApiError> {
    if let Some(token) = &state.token {
        let presented = req
            .headers()
            .get(AUTHORIZATION)
            .and_then(|h| h.to_str().ok())
            .and_then(|h| h.strip_prefix("Bearer "));
        if presented != Some(token.as_str()) {
            return Err(ApiError(
                StatusCode::UNAUTHORIZED,
                "unauthorized",
                "missing or invalid bearer token".into(),
            ));
        }
    }
    Ok(next.run(req).await)
}

type ApiResult<T> = std::result::Result<Json<T>, ApiError>;

// --- writes ---------------------------------------------------------------

async fn health() -> Json<serde_json::Value> {
    Json(json!({ "ok": true }))
}

async fn write(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<WriteBatchDto>,
) -> ApiResult<WriteResultDto> {
    let batch: WriteBatch = body.try_into()?;
    let result = on_store(&state, move |s| s.write(batch)).await?;
    state.wrote();
    Ok(Json(result.into()))
}

#[derive(Deserialize)]
struct UndoReq {
    branch: String,
    author: String,
    /// Only undo the newest batch if it starts at this seq.
    #[serde(default)]
    seq: Option<Seq>,
}

async fn undo(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<UndoReq>,
) -> ApiResult<Option<UndoOutcomeDto>> {
    let id = parse_branch(&body.branch)?;
    let (author, seq) = (body.author, body.seq);
    let outcome = on_store(&state, move |s| s.undo_expecting(id, &author, seq)).await?;
    state.wrote();
    Ok(Json(outcome.map(UndoOutcomeDto::from)))
}

// --- the log ---------------------------------------------------------------

#[derive(Deserialize)]
struct LogReq {
    branch: String,
    entities: Option<Vec<String>>,
    authors: Option<Vec<String>>,
    keys: Option<Vec<String>>,
    since: Option<i64>,
    until: Option<i64>,
    limit: Option<usize>,
    /// `"values"` or `"links"`; both when left out.
    kind: Option<String>,
    #[serde(default)]
    removed: bool,
    after: Option<i64>,
    /// With `after`: when nothing is after it, hold the request this many
    /// milliseconds (at most a minute) for a write to land.
    wait: Option<u64>,
}

impl LogReq {
    fn filter(self) -> std::result::Result<(BranchId, LogFilter, u64), ApiError> {
        let id = parse_branch(&self.branch)?;
        let kind = match self.kind.as_deref() {
            None => None,
            Some("values") => Some(LogKind::Values),
            Some("links") => Some(LogKind::Links),
            Some(other) => {
                return Err(ApiError(StatusCode::BAD_REQUEST, "invalid", format!("kind is values or links, not {other}")))
            }
        };
        let wait = if self.after.is_some() { self.wait.unwrap_or(0).min(60_000) } else { 0 };
        let filter = LogFilter {
            entities: self.entities,
            authors: self.authors,
            keys: self.keys,
            since: self.since,
            until: self.until,
            limit: self.limit,
            kind,
            removed: self.removed,
            after: self.after,
        };
        Ok((id, filter, wait))
    }
}

/// The log: `{ events, head, reset }`. Each event is `{ kind: "value", entity,
/// key, value, event }` or `{ kind: "link", source, destination, link_type,
/// sort, event }`. With `after` and `wait`, an empty answer waits for writes.
async fn log(State(state): State<AppState>, ApiJson(body): ApiJson<LogReq>) -> ApiResult<serde_json::Value> {
    let (id, filter, wait) = body.filter()?;
    let deadline = tokio::time::Instant::now() + std::time::Duration::from_millis(wait);
    let mut written = state.written.subscribe();
    let log = loop {
        written.mark_unchanged();
        let f = filter.clone();
        let log = on_store(&state, move |s| s.log(id, &f)).await?;
        if !log.events.is_empty() || log.reset || tokio::time::Instant::now() >= deadline {
            break log;
        }
        // Nothing yet: wait for a write (one since the read above counts), or the deadline.
        match tokio::time::timeout_at(deadline, written.changed()).await {
            Ok(Ok(())) => continue,
            _ => break log,
        }
    };
    let events: Vec<serde_json::Value> = log
        .events
        .into_iter()
        .map(|c| match c {
            Change::Value(c) => json!({ "kind": "value", "entity": c.entity, "key": c.key, "value": value_to_json(&c.value), "event": EventRefDto::from(c.event) }),
            Change::Link(c) => json!({ "kind": "link", "source": c.source, "destination": c.destination, "link_type": c.link_type, "sort": c.sort, "event": EventRefDto::from(c.event) }),
        })
        .collect();
    Ok(Json(json!({ "events": events, "head": log.head, "reset": log.reset })))
}

// --- history: the two entry points ----------------------------------------

/// `{entry, seq}`: where a page of history starts.
#[derive(Clone, Copy, Deserialize, serde::Serialize)]
struct CursorDto {
    entry: usize,
    seq: Seq,
}

fn cursor_json(c: Option<HistoryCursor>) -> serde_json::Value {
    json!(c.map(|c| CursorDto { entry: c.entry, seq: c.seq }))
}

fn history_entries(entries: Vec<ParentRefDto>) -> std::result::Result<Vec<ParentRef>, ApiError> {
    Ok(entries.into_iter().map(ParentRef::try_from).collect::<Result<_>>()?)
}

#[derive(Deserialize)]
struct ValueHistoryReq {
    entries: Vec<ParentRefDto>,
    entities: Option<Vec<String>>,
    keys: Option<Vec<String>>,
    values: Option<Vec<serde_json::Value>>,
    authors: Option<Vec<String>>,
    #[serde(default)]
    latest: bool,
    limit: usize,
    after: Option<CursorDto>,
}

async fn value_history(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<ValueHistoryReq>,
) -> ApiResult<serde_json::Value> {
    let entries = history_entries(body.entries)?;
    let filter = ValueHistoryFilter {
        entities: body.entities,
        keys: body.keys,
        values: body.values.map(|vs| vs.into_iter().map(value_from_json).collect()),
        authors: body.authors,
        latest: body.latest,
    };
    let after = body.after.map(|c| HistoryCursor { entry: c.entry, seq: c.seq });
    let limit = body.limit;
    let page = on_store(&state, move |s| s.value_history(&entries, &filter, limit, after)).await?;
    let events: Vec<serde_json::Value> = page
        .events
        .into_iter()
        .map(|c| json!({ "kind": "value", "entity": c.entity, "key": c.key, "value": value_to_json(&c.value), "event": EventRefDto::from(c.event) }))
        .collect();
    Ok(Json(json!({ "events": events, "next": cursor_json(page.next) })))
}

#[derive(Deserialize)]
struct LinkHistoryReq {
    entries: Vec<ParentRefDto>,
    sources: Option<Vec<String>>,
    destinations: Option<Vec<String>>,
    link_types: Option<Vec<String>>,
    authors: Option<Vec<String>>,
    #[serde(default)]
    latest: bool,
    limit: usize,
    after: Option<CursorDto>,
}

async fn link_history(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<LinkHistoryReq>,
) -> ApiResult<serde_json::Value> {
    let entries = history_entries(body.entries)?;
    let filter = LinkHistoryFilter {
        sources: body.sources,
        destinations: body.destinations,
        link_types: body.link_types,
        authors: body.authors,
        latest: body.latest,
    };
    let after = body.after.map(|c| HistoryCursor { entry: c.entry, seq: c.seq });
    let limit = body.limit;
    let page = on_store(&state, move |s| s.link_history(&entries, &filter, limit, after)).await?;
    let events: Vec<serde_json::Value> = page
        .events
        .into_iter()
        .map(|c| json!({ "kind": "link", "source": c.source, "destination": c.destination, "link_type": c.link_type, "sort": c.sort, "event": EventRefDto::from(c.event) }))
        .collect();
    Ok(Json(json!({ "events": events, "next": cursor_json(page.next) })))
}

// --- value and link reads -------------------------------------------------

#[derive(Deserialize)]
struct EntitiesReq {
    branch: String,
    entities: Vec<String>,
}

async fn values(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<EntitiesReq>,
) -> ApiResult<serde_json::Value> {
    let id = parse_branch(&body.branch)?;
    let entities = body.entities;
    let map = on_store(&state, move |s| {
        let refs: Vec<&str> = entities.iter().map(String::as_str).collect();
        s.values(id, &refs)
    })
    .await?;
    let obj: serde_json::Map<String, serde_json::Value> = map
        .iter()
        .map(|(id, vals)| (id.clone(), value_map_to_json(vals)))
        .collect();
    Ok(Json(serde_json::Value::Object(obj)))
}

#[derive(Deserialize)]
struct LinksReq {
    branch: String,
    entities: Vec<String>,
    groups: Vec<(String, DirectionDto)>,
}

async fn links(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<LinksReq>,
) -> ApiResult<HashMap<String, Vec<LinkGroupDto>>> {
    let id = parse_branch(&body.branch)?;
    let entities = body.entities;
    let groups: Vec<(String, Direction)> = body
        .groups
        .into_iter()
        .map(|(t, d)| (t, d.into()))
        .collect();
    let map = on_store(&state, move |s| {
        let erefs: Vec<&str> = entities.iter().map(String::as_str).collect();
        let grefs: Vec<(&str, Direction)> = groups.iter().map(|(t, d)| (t.as_str(), *d)).collect();
        s.links(id, &erefs, &grefs)
    })
    .await?;
    let out = map
        .into_iter()
        .map(|(id, groups)| (id, link_groups_to_dto(groups)))
        .collect();
    Ok(Json(out))
}

// --- find / walk / prove --------------------------------------------------

#[derive(Deserialize)]
struct FindReq {
    branch: String,
    filter: FilterDto,
    #[serde(default)]
    options: Option<FindOptionsDto>,
}

async fn find(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<FindReq>,
) -> ApiResult<FindDto> {
    let id = parse_branch(&body.branch)?;
    let filter: Filter = body.filter.into();
    let options: FindOptions = body.options.unwrap_or_default().into();
    let page = on_store(&state, move |s| s.find(id, &filter, options)).await?;
    Ok(Json(page.into()))
}

/// `walk` and `prove` filter on values only: `has_link` is for `find`.
fn values_only(descend: &Option<Filter>, include: &Option<Filter>) -> Result<(), ApiError> {
    if [descend, include].into_iter().flatten().any(Filter::reads_links) {
        return Err(crate::Error::Invalid(
            "has_link works only in find, not in a walk's descend or include".into(),
        )
        .into());
    }
    Ok(())
}

#[derive(Deserialize)]
struct WalkReq {
    branch: String,
    start: Vec<String>,
    follow: FollowDto,
    #[serde(default)]
    descend: Option<FilterDto>,
    #[serde(default)]
    include: Option<FilterDto>,
    /// Paths that the walk does not go below, as if `descend` said no.
    #[serde(default)]
    collapsed: Vec<Vec<String>>,
    #[serde(default)]
    options: Option<WalkOptionsDto>,
}

async fn walk(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<WalkReq>,
) -> ApiResult<WalkDto> {
    let id = parse_branch(&body.branch)?;
    let start = body.start;
    let follow: Follow = body.follow.into();
    let descend = body.descend.map(Filter::from);
    let include = body.include.map(Filter::from);
    values_only(&descend, &include)?;
    let collapsed = body.collapsed.into_iter().collect();
    let options: WalkOptions = body.options.unwrap_or_default().into();
    let result = on_store(&state, move |s| {
        let refs: Vec<&str> = start.iter().map(String::as_str).collect();
        s.walk(
            id,
            &refs,
            &follow,
            node_predicate(descend, collapsed),
            node_predicate(include, Default::default()),
            options,
        )
    })
    .await?;
    Ok(Json(result.into()))
}

#[derive(Deserialize)]
struct ProveReq {
    branch: String,
    /// The walk query: as in `/walk`.
    start: Vec<String>,
    follow: FollowDto,
    #[serde(default)]
    descend: Option<FilterDto>,
    #[serde(default)]
    include: Option<FilterDto>,
    #[serde(default)]
    collapsed: Vec<Vec<String>>,
    /// The entity to prove the walk emits.
    item: String,
    #[serde(default)]
    options: Option<ProveOptionsDto>,
}

async fn prove(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<ProveReq>,
) -> ApiResult<ProveDto> {
    let id = parse_branch(&body.branch)?;
    let start = body.start;
    let item = body.item;
    let follow: Follow = body.follow.into();
    let descend = body.descend.map(Filter::from);
    let include = body.include.map(Filter::from);
    values_only(&descend, &include)?;
    let collapsed = body.collapsed.into_iter().collect();
    let options: ProveOptions = body.options.unwrap_or_default().into();
    let result = on_store(&state, move |s| {
        let refs: Vec<&str> = start.iter().map(String::as_str).collect();
        s.prove(
            id,
            &refs,
            &item,
            &follow,
            node_predicate(descend, collapsed),
            node_predicate(include, Default::default()),
            options,
        )
    })
    .await?;
    Ok(Json(result.into()))
}

// --- branches -------------------------------------------------------------

async fn branches(State(state): State<AppState>) -> ApiResult<Vec<BranchInfoDto>> {
    let list = on_store(&state, |s| s.branches()).await?;
    Ok(Json(list.into_iter().map(Into::into).collect()))
}

/// The caller chooses the branch's id (a UUID); there is no name.
#[derive(Deserialize)]
struct CreateBranchReq {
    id: String,
    #[serde(default)]
    parents: Vec<ParentRefDto>,
}

async fn create_branch(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<CreateBranchReq>,
) -> ApiResult<serde_json::Value> {
    let id = parse_branch(&body.id)?;
    let parents: Vec<ParentRef> = body
        .parents
        .into_iter()
        .map(ParentRef::try_from)
        .collect::<Result<_>>()?;
    let id = on_store(&state, move |s| s.create_branch(id, &parents)).await?;
    Ok(Json(json!({ "branch": id.to_string() })))
}

#[derive(Deserialize)]
struct ForkReq {
    from: String,
    id: String,
}

async fn fork(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<ForkReq>,
) -> ApiResult<serde_json::Value> {
    let from = parse_branch(&body.from)?;
    let id = parse_branch(&body.id)?;
    let id = on_store(&state, move |s| s.fork(from, id)).await?;
    Ok(Json(json!({ "branch": id.to_string() })))
}

#[derive(Deserialize)]
struct MergeReq {
    into: String,
    from: String,
}

async fn merge(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<MergeReq>,
) -> ApiResult<serde_json::Value> {
    let into = parse_branch(&body.into)?;
    let from = parse_branch(&body.from)?;
    on_store(&state, move |s| s.merge(into, from)).await?;
    state.wrote();
    Ok(Json(json!({})))
}

#[derive(Deserialize)]
struct SetParentsReq {
    branch: String,
    #[serde(default)]
    parents: Vec<ParentRefDto>,
}

async fn set_parents(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<SetParentsReq>,
) -> ApiResult<serde_json::Value> {
    let id = parse_branch(&body.branch)?;
    let parents: Vec<ParentRef> = body
        .parents
        .into_iter()
        .map(ParentRef::try_from)
        .collect::<Result<_>>()?;
    on_store(&state, move |s| s.set_parents(id, &parents)).await?;
    state.wrote();
    Ok(Json(json!({})))
}

#[derive(Deserialize)]
struct ArchiveBranchReq {
    branch: String,
    archived: bool,
}

async fn archive_branch(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<ArchiveBranchReq>,
) -> ApiResult<serde_json::Value> {
    let id = parse_branch(&body.branch)?;
    let archived = body.archived;
    on_store(&state, move |s| s.archive_branch(id, archived)).await?;
    Ok(Json(json!({})))
}
