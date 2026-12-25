//! A thin HTTP wrapper over a minimal subset of the public API: JSON in,
//! JSON out, 18 endpoints, no business logic. Behind the `server` cargo feature.
//!
//! An embedder opens a [`Store`], registers any write middleware, then builds
//! a router with [`router`] or serves it with [`serve`]. The store is not
//! `Sync`, so it lives behind an `Arc<Mutex<..>>` and every call runs in
//! `tokio::task::spawn_blocking`.

mod dto;
mod error;

use std::collections::{BTreeMap, HashMap};
use std::net::SocketAddr;
use std::sync::{Arc, Mutex};

use axum::extract::State;
use axum::http::header::AUTHORIZATION;
use axum::http::StatusCode;
use axum::response::Response;
use axum::routing::{get, post};
use axum::{middleware, Json, Router};
use serde::{Deserialize, Serialize};
use serde_json::json;
use tokio::net::TcpListener;

use crate::error::Result;
use crate::store::Store;
use crate::types::{Direction, ParentRef, Seq, WriteBatch};
use crate::{Cursor, EventOrder, FindQuery, LinkFilter, Range, Rules, Scope, ValueFilter, WalkQuery};
use dto::{
    parse_branch, value_from_json, value_map_to_json, value_to_json, BranchInfoDto, DirectionDto, EventRefDto,
    LinkDto, ParentRefDto, UndoOutcomeDto, WriteBatchDto, WriteResultDto,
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
    /// Bumped after every call that may add events: `/head` held open (`wait`) wakes on it.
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
        .route("/value_events", post(value_events))
        .route("/link_events", post(link_events))
        .route("/values", post(values))
        .route("/links", post(links))
        .route("/find", post(find))
        .route("/walk", post(walk))
        .route("/prove", post(prove))
        .route("/head", post(head))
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

// --- reads ------------------------------------------------------------------

/// What a read covers: `branch` (and `at`, a time), or `ranges`.
#[derive(Deserialize)]
struct ScopeDto {
    branch: Option<String>,
    at: Option<i64>,
    ranges: Option<Vec<RangeDto>>,
}

#[derive(Deserialize)]
struct RangeDto {
    branch: String,
    min: Option<Seq>,
    max: Option<Seq>,
}

impl ScopeDto {
    fn scope(self) -> std::result::Result<Scope, ApiError> {
        match (self.branch, self.ranges) {
            (Some(b), None) => Ok(Scope::Branch { branch: parse_branch(&b)?, at: self.at }),
            (None, Some(rs)) => Ok(Scope::Ranges(
                rs.into_iter()
                    .map(|r| Ok(Range { branch: parse_branch(&r.branch)?, min: r.min, max: r.max }))
                    .collect::<Result<_>>()?,
            )),
            _ => Err(ApiError::invalid("give either branch (and at) or ranges")),
        }
    }
}

#[derive(Deserialize, Serialize)]
#[serde(untagged)]
enum CursorDto {
    Seq { range: usize, seq: Seq },
    Entity { entity: String },
}

impl From<CursorDto> for Cursor {
    fn from(c: CursorDto) -> Self {
        match c {
            CursorDto::Seq { range, seq } => Cursor::Seq { range, seq },
            CursorDto::Entity { entity } => Cursor::Entity(entity),
        }
    }
}

impl From<Cursor> for CursorDto {
    fn from(c: Cursor) -> Self {
        match c {
            Cursor::Seq { range, seq } => CursorDto::Seq { range, seq },
            Cursor::Entity(entity) => CursorDto::Entity { entity },
        }
    }
}

#[derive(Deserialize, Default, Clone, Copy)]
#[serde(rename_all = "snake_case")]
enum OrderDto {
    #[default]
    Seq,
    SeqDesc,
    Entity,
}

impl From<OrderDto> for EventOrder {
    fn from(o: OrderDto) -> Self {
        match o {
            OrderDto::Seq => EventOrder::Seq,
            OrderDto::SeqDesc => EventOrder::SeqDesc,
            OrderDto::Entity => EventOrder::Entity,
        }
    }
}

#[derive(Deserialize)]
struct ValueEventsReq {
    #[serde(flatten)]
    scope: ScopeDto,
    entities: Option<Vec<String>>,
    keys: Option<Vec<String>>,
    values: Option<Vec<serde_json::Value>>,
    authors: Option<Vec<String>>,
    #[serde(default)]
    latest: bool,
    #[serde(default)]
    order: OrderDto,
    after: Option<CursorDto>,
    limit: usize,
}

async fn value_events(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<ValueEventsReq>,
) -> ApiResult<serde_json::Value> {
    let scope = body.scope.scope()?;
    let filter = ValueFilter {
        entities: body.entities,
        keys: body.keys,
        values: body.values.map(|vs| vs.into_iter().map(value_from_json).collect()),
        authors: body.authors,
        latest: body.latest,
    };
    let (order, after, limit) = (body.order.into(), body.after.map(Cursor::from), body.limit);
    let page = on_store(&state, move |s| s.value_events_page(&scope, &filter, order, after.as_ref(), limit)).await?;
    let events: Vec<serde_json::Value> = page
        .events
        .into_iter()
        .map(|c| json!({ "entity": c.entity, "key": c.key, "value": value_to_json(&c.value), "event": EventRefDto::from(c.event) }))
        .collect();
    Ok(Json(json!({ "events": events, "next": page.next.map(CursorDto::from) })))
}

#[derive(Deserialize)]
struct LinkEventsReq {
    #[serde(flatten)]
    scope: ScopeDto,
    sources: Option<Vec<String>>,
    destinations: Option<Vec<String>>,
    link_types: Option<Vec<String>>,
    authors: Option<Vec<String>>,
    #[serde(default)]
    latest: bool,
    #[serde(default)]
    order: OrderDto,
    after: Option<CursorDto>,
    limit: usize,
}

async fn link_events(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<LinkEventsReq>,
) -> ApiResult<serde_json::Value> {
    let scope = body.scope.scope()?;
    let filter = LinkFilter {
        sources: body.sources,
        destinations: body.destinations,
        link_types: body.link_types,
        authors: body.authors,
        latest: body.latest,
    };
    let (order, after, limit) = (body.order.into(), body.after.map(Cursor::from), body.limit);
    let page = on_store(&state, move |s| s.link_events_page(&scope, &filter, order, after.as_ref(), limit)).await?;
    let events: Vec<serde_json::Value> = page
        .events
        .into_iter()
        .map(|c| {
            json!({ "source": c.source, "destination": c.destination, "link_type": c.link_type, "sort": c.sort, "event": EventRefDto::from(c.event) })
        })
        .collect();
    Ok(Json(json!({ "events": events, "next": page.next.map(CursorDto::from) })))
}

#[derive(Deserialize)]
struct ValuesReq {
    #[serde(flatten)]
    scope: ScopeDto,
    entities: Vec<String>,
    keys: Option<Vec<String>>,
}

async fn values(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<ValuesReq>,
) -> ApiResult<serde_json::Value> {
    let scope = body.scope.scope()?;
    let (entities, keys) = (body.entities, body.keys);
    let map = on_store(&state, move |s| {
        let refs: Vec<&str> = entities.iter().map(String::as_str).collect();
        s.values(&scope, &refs, keys.as_deref())
    })
    .await?;
    Ok(Json(values_json(map)))
}

fn values_json(map: HashMap<String, BTreeMap<String, crate::Value>>) -> serde_json::Value {
    serde_json::Value::Object(map.iter().map(|(id, vals)| (id.clone(), value_map_to_json(vals))).collect())
}

#[derive(Deserialize)]
struct LinksReq {
    #[serde(flatten)]
    scope: ScopeDto,
    entities: Vec<String>,
    direction: DirectionDto,
    link_types: Option<Vec<String>>,
}

async fn links(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<LinksReq>,
) -> ApiResult<HashMap<String, BTreeMap<String, Vec<LinkDto>>>> {
    let scope = body.scope.scope()?;
    let (entities, direction, types) = (body.entities, Direction::from(body.direction), body.link_types);
    let map = on_store(&state, move |s| {
        let refs: Vec<&str> = entities.iter().map(String::as_str).collect();
        s.links(&scope, &refs, direction, types.as_deref())
    })
    .await?;
    Ok(Json(
        map.into_iter()
            .map(|(id, groups)| (id, groups.into_iter().map(|(t, ls)| (t, ls.into_iter().map(LinkDto::from).collect())).collect()))
            .collect(),
    ))
}

#[derive(Deserialize)]
struct FindReq {
    #[serde(flatten)]
    scope: ScopeDto,
    #[serde(default)]
    values: BTreeMap<String, Vec<serde_json::Value>>,
    authors: Option<Vec<String>>,
    #[serde(default)]
    confirm: bool,
    after: Option<String>,
    limit: usize,
}

async fn find(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<FindReq>,
) -> ApiResult<serde_json::Value> {
    let scope = body.scope.scope()?;
    let query = FindQuery {
        values: body.values.into_iter().map(|(k, vs)| (k, vs.into_iter().map(value_from_json).collect())).collect(),
        authors: body.authors,
        confirm: body.confirm,
    };
    let (after, limit) = (body.after, body.limit);
    let page = on_store(&state, move |s| s.find(&scope, &query, after.as_deref(), limit)).await?;
    Ok(Json(json!({ "ids": page.ids, "next": page.next })))
}

type RulesDto = BTreeMap<String, Vec<(String, DirectionDto)>>;

fn rules(r: RulesDto) -> Rules {
    r.into_iter().map(|(t, v)| (t, v.into_iter().map(|(l, d)| (l, d.into())).collect())).collect()
}

#[derive(Deserialize)]
struct WalkReq {
    #[serde(flatten)]
    scope: ScopeDto,
    start: Vec<String>,
    links: RulesDto,
    width: usize,
    depth: usize,
    #[serde(default)]
    collapse: Vec<String>,
    keys: Option<Vec<String>>,
}

async fn walk(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<WalkReq>,
) -> ApiResult<serde_json::Value> {
    let scope = body.scope.scope()?;
    let query = WalkQuery {
        start: body.start,
        links: rules(body.links),
        width: body.width,
        depth: body.depth,
        collapse: body.collapse,
        keys: body.keys,
    };
    let result = on_store(&state, move |s| s.walk(&scope, &query)).await?;
    let links: serde_json::Map<String, serde_json::Value> = result
        .links
        .into_iter()
        .map(|(id, groups)| {
            let groups: Vec<serde_json::Value> = groups
                .into_iter()
                .map(|((t, d), ls)| {
                    json!({ "link_type": t, "direction": DirectionDto::from(d), "links": ls.into_iter().map(LinkDto::from).collect::<Vec<_>>() })
                })
                .collect();
            (id, serde_json::Value::Array(groups))
        })
        .collect();
    Ok(Json(json!({ "values": values_json(result.values), "links": links })))
}

#[derive(Deserialize)]
struct ProveReq {
    #[serde(flatten)]
    scope: ScopeDto,
    start: String,
    target: String,
    links: RulesDto,
    max_depth: usize,
}

async fn prove(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<ProveReq>,
) -> ApiResult<serde_json::Value> {
    let scope = body.scope.scope()?;
    let (start, target, links, depth) = (body.start, body.target, rules(body.links), body.max_depth);
    let path = on_store(&state, move |s| s.prove(&scope, &start, &target, &links, depth)).await?;
    Ok(Json(json!({ "path": path })))
}

#[derive(Deserialize)]
struct HeadReq {
    branch: String,
    /// Hold the request until the head is past this, for at most `wait` ms
    /// (a minute at most).
    after: Option<Seq>,
    wait: Option<u64>,
}

async fn head(
    State(state): State<AppState>,
    ApiJson(body): ApiJson<HeadReq>,
) -> ApiResult<serde_json::Value> {
    let id = parse_branch(&body.branch)?;
    let deadline = tokio::time::Instant::now() + std::time::Duration::from_millis(body.wait.unwrap_or(0).min(60_000));
    let mut written = state.written.subscribe();
    loop {
        written.mark_unchanged();
        let head = on_store(&state, move |s| s.branch(id)).await?.head;
        if body.after.is_none_or(|a| head != a) {
            return Ok(Json(json!({ "head": head })));
        }
        if tokio::time::timeout_at(deadline, written.changed()).await.is_err() {
            return Ok(Json(json!({ "head": head })));
        }
    }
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
