//! The Rust AST helper for hive-shape-rust.
//!
//! Reads Rust source through `syn` and writes EDN on stdout. Five modes:
//!
//!     rustast -probe                 is a tree readable right now
//!     rustast -vocab [visit.rs]      the node universe, derived from syn
//!     rustast parse <file>           one file's declarations
//!     rustast index <root>           a crate's declarations
//!     rustast refs  <root> <id>      every site of one declaration
//!
//! Every mode writes a map. A failure is a `{:error ... :reason "..."}` value
//! rather than a non-zero exit with an empty answer, because a caller must be
//! able to tell a broken helper from an empty crate.

use proc_macro2::{TokenStream, TokenTree};
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::str::FromStr;
use syn::spanned::Spanned;
use syn::{ForeignItem, ImplItem, Item, TraitItem, Type};

// ---------------------------------------------------------------- EDN output

fn q(s: &str) -> String {
    let mut o = String::with_capacity(s.len() + 2);
    o.push('"');
    for c in s.chars() {
        match c {
            '"' => o.push_str("\\\""),
            '\\' => o.push_str("\\\\"),
            '\n' => o.push_str("\\n"),
            '\r' => o.push_str("\\r"),
            '\t' => o.push_str("\\t"),
            _ => o.push(c),
        }
    }
    o.push('"');
    o
}

fn fail(err: &str, reason: &str) -> ! {
    println!("{{:error {} :reason {}}}", err, q(reason));
    std::process::exit(0);
}

// ---------------------------------------------------------------- decls

#[derive(Clone)]
struct Decl {
    tag: String,
    name: String,
    container: String,
    module: String,
    file: String,
    id: String,
    line: usize,
    end_line: usize,
    exported: bool,
    test: bool,
    src: String,
}

impl Decl {
    fn edn(&self) -> String {
        format!(
            "{{:id {} :tag {} :name {} :container {} :module {} :file {} \
             :line {} :end-line {} :exported {} :test {} :src {}}}",
            q(&self.id),
            q(&self.tag),
            q(&self.name),
            q(&self.container),
            q(&self.module),
            q(&self.file),
            self.line,
            self.end_line,
            self.exported,
            self.test,
            q(&self.src)
        )
    }
}

/// The lines `[start, end]` of `src`, 1-based and inclusive, joined back.
///
/// Line slicing rather than `Span::byte_range` because an extent is what an
/// edit splices, and hive-shape's extent is a line pair. The two agree on
/// every item that starts and ends a line, which is every item `rustfmt` has
/// touched.
fn lines_of(lines: &[&str], start: usize, end: usize) -> String {
    if start == 0 || start > lines.len() {
        return String::new();
    }
    let e = end.min(lines.len());
    lines[start - 1..e].join("\n")
}

fn type_name(t: &Type) -> String {
    match t {
        Type::Path(p) => p
            .path
            .segments
            .last()
            .map(|s| s.ident.to_string())
            .unwrap_or_else(|| "_".into()),
        Type::Reference(r) => type_name(&r.elem),
        Type::Group(g) => type_name(&g.elem),
        Type::Paren(p) => type_name(&p.elem),
        Type::Slice(s) => format!("[{}]", type_name(&s.elem)),
        Type::Tuple(_) => "()".into(),
        _ => "_".into(),
    }
}

fn attr_is(attrs: &[syn::Attribute], name: &str) -> bool {
    attrs.iter().any(|a| a.path().is_ident(name))
}

/// True when the item carries `#[cfg(test)]`.
fn cfg_test(attrs: &[syn::Attribute]) -> bool {
    attrs.iter().any(|a| {
        if !a.path().is_ident("cfg") {
            return false;
        }
        a.meta
            .require_list()
            .map(|l| l.tokens.to_string().contains("test"))
            .unwrap_or(false)
    })
}

fn is_pub(vis: &syn::Visibility) -> bool {
    !matches!(vis, syn::Visibility::Inherited)
}

fn mk_id(module: &str, container: &str, name: &str) -> String {
    if container.is_empty() {
        format!("{}/{}", module, name)
    } else {
        format!("{}/{}.{}", module, container, name)
    }
}

struct Ctx<'a> {
    lines: &'a [&'a str],
    module: String,
    file: String,
}

#[allow(clippy::too_many_arguments)]
fn push(
    out: &mut Vec<Decl>,
    ctx: &Ctx,
    tag: &str,
    name: String,
    container: &str,
    span: proc_macro2::Span,
    exported: bool,
    test: bool,
) {
    let line = span.start().line;
    let end_line = span.end().line;
    let id = mk_id(&ctx.module, container, &name);
    out.push(Decl {
        tag: tag.to_string(),
        name,
        container: container.to_string(),
        module: ctx.module.clone(),
        file: ctx.file.clone(),
        id,
        line,
        end_line,
        exported,
        test,
        src: lines_of(ctx.lines, line, end_line),
    });
}

fn walk_items(items: &[Item], ctx: &Ctx, container: &str, in_test: bool, out: &mut Vec<Decl>) {
    for it in items {
        walk_item(it, ctx, container, in_test, out);
    }
}

fn walk_item(it: &Item, ctx: &Ctx, container: &str, in_test: bool, out: &mut Vec<Decl>) {
    let sp = it.span();
    match it {
        Item::Const(x) => push(out, ctx, "Item::Const", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        Item::Enum(x) => push(out, ctx, "Item::Enum", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        Item::ExternCrate(x) => push(out, ctx, "Item::ExternCrate", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        Item::Fn(x) => {
            let t = in_test || attr_is(&x.attrs, "test");
            push(out, ctx, "Item::Fn", x.sig.ident.to_string(), container, sp, is_pub(&x.vis), t)
        }
        Item::ForeignMod(x) => {
            push(out, ctx, "Item::ForeignMod", "extern".into(), container, sp, false, in_test);
            for fi in &x.items {
                walk_foreign_item(fi, ctx, container, in_test, out);
            }
        }
        Item::Impl(x) => {
            let ty = type_name(&x.self_ty);
            let c = match &x.trait_ {
                // syn 3 dropped the negative-impl `Option<Not>` slot that
                // syn 2 carried here, so this tuple is a PAIR, not a triple.
                Some((path, _)) => {
                    let tr = path
                        .segments
                        .last()
                        .map(|s| s.ident.to_string())
                        .unwrap_or_else(|| "_".into());
                    format!("{}#{}", ty, tr)
                }
                None => ty,
            };
            // `impl:` prefixed, because an impl block has no name of its own
            // and would otherwise mint the id its own struct already holds.
            push(out, ctx, "Item::Impl", format!("impl:{}", c), container, sp, false, in_test);
            for ii in &x.items {
                walk_impl_item(ii, ctx, &c, in_test, out);
            }
        }
        Item::Macro(x) => {
            let n = x
                .ident
                .as_ref()
                .map(|i| i.to_string())
                .unwrap_or_else(|| "macro".into());
            push(out, ctx, "Item::Macro", n, container, sp, false, in_test)
        }
        Item::Mod(x) => {
            let t = in_test || cfg_test(&x.attrs);
            push(out, ctx, "Item::Mod", x.ident.to_string(), container, sp, is_pub(&x.vis), t);
            if let Some((_, items)) = &x.content {
                let inner = Ctx {
                    lines: ctx.lines,
                    module: format!("{}.{}", ctx.module, x.ident),
                    file: ctx.file.clone(),
                };
                walk_items(items, &inner, "", t, out);
            }
        }
        Item::Static(x) => push(out, ctx, "Item::Static", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        Item::Struct(x) => push(out, ctx, "Item::Struct", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        Item::Trait(x) => {
            let c = x.ident.to_string();
            push(out, ctx, "Item::Trait", c.clone(), container, sp, is_pub(&x.vis), in_test);
            for ti in &x.items {
                walk_trait_item(ti, ctx, &c, in_test, out);
            }
        }
        Item::TraitAlias(x) => push(out, ctx, "Item::TraitAlias", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        Item::Type(x) => push(out, ctx, "Item::Type", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        Item::Union(x) => push(out, ctx, "Item::Union", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        Item::Use(x) => push(out, ctx, "Item::Use", "use".into(), container, sp, is_pub(&x.vis), in_test),
        Item::Verbatim(_) => push(out, ctx, "Item::Verbatim", "verbatim".into(), container, sp, false, in_test),
        _ => push(out, ctx, "Item::Unknown", "unknown".into(), container, sp, false, in_test),
    }
}

fn walk_impl_item(ii: &ImplItem, ctx: &Ctx, container: &str, in_test: bool, out: &mut Vec<Decl>) {
    let sp = ii.span();
    match ii {
        ImplItem::Const(x) => push(out, ctx, "ImplItem::Const", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        ImplItem::Fn(x) => {
            let t = in_test || attr_is(&x.attrs, "test");
            push(out, ctx, "ImplItem::Fn", x.sig.ident.to_string(), container, sp, is_pub(&x.vis), t)
        }
        ImplItem::Type(x) => push(out, ctx, "ImplItem::Type", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        ImplItem::Macro(_) => push(out, ctx, "ImplItem::Macro", "macro".into(), container, sp, false, in_test),
        ImplItem::Verbatim(_) => push(out, ctx, "ImplItem::Verbatim", "verbatim".into(), container, sp, false, in_test),
        _ => push(out, ctx, "ImplItem::Unknown", "unknown".into(), container, sp, false, in_test),
    }
}

fn walk_trait_item(ti: &TraitItem, ctx: &Ctx, container: &str, in_test: bool, out: &mut Vec<Decl>) {
    let sp = ti.span();
    match ti {
        TraitItem::Const(x) => push(out, ctx, "TraitItem::Const", x.ident.to_string(), container, sp, true, in_test),
        TraitItem::Fn(x) => push(out, ctx, "TraitItem::Fn", x.sig.ident.to_string(), container, sp, true, in_test),
        TraitItem::Type(x) => push(out, ctx, "TraitItem::Type", x.ident.to_string(), container, sp, true, in_test),
        TraitItem::Macro(_) => push(out, ctx, "TraitItem::Macro", "macro".into(), container, sp, false, in_test),
        TraitItem::Verbatim(_) => push(out, ctx, "TraitItem::Verbatim", "verbatim".into(), container, sp, false, in_test),
        _ => push(out, ctx, "TraitItem::Unknown", "unknown".into(), container, sp, false, in_test),
    }
}

fn walk_foreign_item(fi: &ForeignItem, ctx: &Ctx, container: &str, in_test: bool, out: &mut Vec<Decl>) {
    let sp = fi.span();
    match fi {
        ForeignItem::Fn(x) => push(out, ctx, "ForeignItem::Fn", x.sig.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        ForeignItem::Static(x) => push(out, ctx, "ForeignItem::Static", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        ForeignItem::Type(x) => push(out, ctx, "ForeignItem::Type", x.ident.to_string(), container, sp, is_pub(&x.vis), in_test),
        ForeignItem::Macro(_) => push(out, ctx, "ForeignItem::Macro", "macro".into(), container, sp, false, in_test),
        ForeignItem::Verbatim(_) => push(out, ctx, "ForeignItem::Verbatim", "verbatim".into(), container, sp, false, in_test),
        _ => push(out, ctx, "ForeignItem::Unknown", "unknown".into(), container, sp, false, in_test),
    }
}

// ---------------------------------------------------------------- files

/// True when any path SEGMENT is a build artifact or VCS directory.
///
/// By segment, never by substring: a crate legitimately named `target-spec`
/// contains "target" and must not be skipped.
fn artifact_path(p: &Path) -> bool {
    p.components().any(|c| {
        let s = c.as_os_str().to_string_lossy();
        s == "target" || s == ".git" || s == "node_modules" || s == ".cargo"
    })
}

fn rust_files(root: &Path, out: &mut Vec<PathBuf>) {
    let rd = match fs::read_dir(root) {
        Ok(rd) => rd,
        Err(_) => return,
    };
    for e in rd.flatten() {
        let p = e.path();
        if artifact_path(&p) {
            continue;
        }
        if p.is_dir() {
            rust_files(&p, out);
        } else if p.extension().map(|x| x == "rs").unwrap_or(false) {
            out.push(p);
        }
    }
}

/// `src/store.rs` under root -> `src.store`. The module path is the FILE path,
/// dotted, because that is what addresses a declaration before name resolution
/// exists. `mod` blocks extend it further, in `walk_item`.
fn module_of(root: &Path, file: &Path) -> String {
    let rel = file.strip_prefix(root).unwrap_or(file);
    let mut s = rel.with_extension("").to_string_lossy().replace('/', ".");
    if s.ends_with(".mod") {
        s.truncate(s.len() - 4);
    }
    s
}

fn parse_one(path: &Path, module: String) -> Result<Vec<Decl>, String> {
    let src = fs::read_to_string(path).map_err(|e| e.to_string())?;
    let file = syn::parse_file(&src).map_err(|e| e.to_string())?;
    let lines: Vec<&str> = src.split('\n').collect();
    let ctx = Ctx {
        lines: &lines,
        module,
        file: path.to_string_lossy().to_string(),
    };
    let mut out = Vec::new();
    walk_items(&file.items, &ctx, "", false, &mut out);
    Ok(out)
}

// ---------------------------------------------------------------- modes

fn mode_parse(path: &str) {
    let p = Path::new(path);
    let src = match fs::read_to_string(p) {
        Ok(s) => s,
        Err(e) => fail(":rustast/unreadable", &e.to_string()),
    };
    let module = p
        .file_stem()
        .map(|s| s.to_string_lossy().to_string())
        .unwrap_or_else(|| "snippet".into());
    match parse_one(p, module) {
        Err(e) => {
            println!(
                "{{:error :rustast/parse-failed :reason {} :src {}}}",
                q(&e),
                q(&src)
            );
        }
        Ok(decls) => {
            let body: Vec<String> = decls.iter().map(|d| d.edn()).collect();
            println!("{{:src {} :decls [{}]}}", q(&src), body.join(" "));
        }
    }
}

/// The path a caller sees: relative to the indexed root, always.
fn rel(root: &Path, file: &Path) -> String {
    file.strip_prefix(root)
        .unwrap_or(file)
        .to_string_lossy()
        .to_string()
}

fn mode_index(root: &str) {
    let rootp = Path::new(root);
    let mut files = Vec::new();
    rust_files(rootp, &mut files);
    files.sort();

    let mut nodes: Vec<String> = Vec::new();
    let mut errors: Vec<String> = Vec::new();
    let mut packages: Vec<String> = Vec::new();

    for f in &files {
        let module = module_of(rootp, f);
        match parse_one(f, module.clone()) {
            Ok(decls) => {
                packages.push(format!(
                    "{{:name {} :file {}}}",
                    q(&module),
                    q(&rel(rootp, f))
                ));
                for d in &decls {
                    let mut d = d.clone();
                    d.file = rel(rootp, f);
                    nodes.push(d.edn());
                }
            }
            Err(e) => errors.push(format!(
                "{{:file {} :reason {}}}",
                q(&rel(rootp, f)),
                q(&e)
            )),
        }
    }
    println!(
        "{{:root {} :packages [{}] :nodes [{}] :errors [{}]}}",
        q(root),
        packages.join(" "),
        nodes.join(" "),
        errors.join(" ")
    );
}

/// Every identifier token in `src` whose text is `name`.
///
/// Token-level, so a name inside a string literal or a comment is NOT a hit,
/// which is the whole reason this is not a text search. It IS still lexical:
/// two declarations sharing a bare name share their use sites.
fn ident_sites(src: &str, name: &str) -> Vec<(usize, usize, usize)> {
    let ts = match TokenStream::from_str(src) {
        Ok(ts) => ts,
        Err(_) => return Vec::new(),
    };
    let mut out = Vec::new();
    let mut stack: Vec<TokenTree> = ts.into_iter().collect();
    stack.reverse();
    while let Some(tt) = stack.pop() {
        match tt {
            TokenTree::Group(g) => {
                let mut inner: Vec<TokenTree> = g.stream().into_iter().collect();
                inner.reverse();
                stack.extend(inner);
            }
            TokenTree::Ident(id) => {
                if id == name {
                    let sp = id.span();
                    let s = sp.start();
                    let e = sp.end();
                    out.push((s.line, s.column + 1, e.column + 1));
                }
            }
            _ => {}
        }
    }
    out.sort();
    out
}

fn mode_refs(root: &str, id: &str) {
    let rootp = Path::new(root);
    let mut files = Vec::new();
    rust_files(rootp, &mut files);
    files.sort();

    // Locate the declaration the id names, so the def site is RESOLVED even
    // though the use sites are only matched.
    let mut name = String::new();
    let mut def_file = String::new();
    let mut def_line = 0usize;
    let mut def_end = 0usize;
    for f in &files {
        if let Ok(decls) = parse_one(f, module_of(rootp, f)) {
            if let Some(d) = decls.iter().find(|d| d.id == id) {
                name = d.name.clone();
                def_file = d.file.clone();
                def_line = d.line;
                def_end = d.end_line;
                break;
            }
        }
    }
    if name.is_empty() {
        println!(
            "{{:error :rustast/unknown-id :reason {}}}",
            q(&format!("no declaration is indexed as {}", id))
        );
        return;
    }

    // The def site is the FIRST occurrence of the name inside the
    // declaration's own extent. Not the extent's start line: an item's span
    // begins at its doc comment, several lines above the name token.
    let mut sites: Vec<String> = Vec::new();
    let mut errors: Vec<String> = Vec::new();
    let mut def_taken = false;
    for f in &files {
        let fs_name = f.to_string_lossy().to_string();
        let shown = rel(rootp, f);
        match fs::read_to_string(f) {
            Ok(src) => {
                for (line, col, end_col) in ident_sites(&src, &name) {
                    let is_def = !def_taken
                        && fs_name == def_file
                        && line >= def_line
                        && line <= def_end;
                    if is_def {
                        def_taken = true;
                    }
                    sites.push(format!(
                        "{{:file {} :line {} :col {} :end-col {} :kind {}}}",
                        q(&shown),
                        line,
                        col,
                        end_col,
                        if is_def { ":def" } else { ":use" }
                    ));
                }
            }
            Err(e) => errors.push(format!("{{:file {} :reason {}}}", q(&shown), q(&e.to_string()))),
        }
    }
    println!(
        "{{:root {} :id {} :name {} :sites [{}] :errors [{}]}}",
        q(root),
        q(id),
        q(&name),
        sites.join(" "),
        errors.join(" ")
    );
}

// ---------------------------------------------------------------- vocab

/// Find syn's own generated visitor in the cargo registry.
///
/// That file is the machine-readable description of Rust's node universe AS
/// SYN MODELS IT: codegen writes one `match` arm per variant of every syntax
/// tree enum. Deriving the vocabulary from it, rather than typing a list,
/// is the Rust spelling of reading `@typeInfo` off a Zig enum.
fn find_syn_visit() -> Option<PathBuf> {
    let home = std::env::var("CARGO_HOME")
        .ok()
        .map(PathBuf::from)
        .or_else(|| std::env::var("HOME").ok().map(|h| PathBuf::from(h).join(".cargo")))?;
    let src = home.join("registry").join("src");
    let mut best: Option<PathBuf> = None;
    let mut best_name = String::new();
    for reg in fs::read_dir(&src).ok()?.flatten() {
        for cr in fs::read_dir(reg.path()).ok()?.flatten() {
            let n = cr.file_name().to_string_lossy().to_string();
            if n.starts_with("syn-") {
                let v = cr.path().join("src").join("gen").join("visit.rs");
                if v.exists() && n > best_name {
                    best_name = n;
                    best = Some(v);
                }
            }
        }
    }
    best
}

/// Collect `crate::Enum::Variant` paths out of every match arm in `visit.rs`.
fn collect_variants(file: &syn::File, into: &mut BTreeMap<String, Vec<String>>) {
    fn from_pat(p: &syn::Pat, into: &mut BTreeMap<String, Vec<String>>) {
        let path = match p {
            syn::Pat::TupleStruct(t) => Some(&t.path),
            syn::Pat::Path(t) => Some(&t.path),
            syn::Pat::Struct(t) => Some(&t.path),
            _ => None,
        };
        if let Some(path) = path {
            let segs: Vec<String> = path.segments.iter().map(|s| s.ident.to_string()).collect();
            if segs.len() == 3 && segs[0] == "crate" {
                let e = into.entry(segs[1].clone()).or_default();
                if !e.contains(&segs[2]) {
                    e.push(segs[2].clone());
                }
            }
        }
    }
    fn from_expr(e: &syn::Expr, into: &mut BTreeMap<String, Vec<String>>) {
        if let syn::Expr::Match(m) = e {
            for arm in &m.arms {
                from_pat(&arm.pat, into);
                from_expr(&arm.body, into);
            }
        }
        if let syn::Expr::Block(b) = e {
            for st in &b.block.stmts {
                if let syn::Stmt::Expr(x, _) = st {
                    from_expr(x, into);
                }
            }
        }
    }
    for it in &file.items {
        if let Item::Fn(f) = it {
            for st in &f.block.stmts {
                if let syn::Stmt::Expr(x, _) = st {
                    from_expr(x, into);
                }
            }
        }
    }
}

fn mode_vocab(arg: Option<&str>) {
    let path = match arg {
        Some(p) => PathBuf::from(p),
        None => match find_syn_visit() {
            Some(p) => p,
            None => fail(
                ":rustast/no-syn-source",
                "syn's src/gen/visit.rs was not found under CARGO_HOME/registry/src",
            ),
        },
    };
    let src = match fs::read_to_string(&path) {
        Ok(s) => s,
        Err(e) => fail(":rustast/unreadable", &e.to_string()),
    };
    let file = match syn::parse_file(&src) {
        Ok(f) => f,
        Err(e) => fail(":rustast/parse-failed", &e.to_string()),
    };
    let mut m: BTreeMap<String, Vec<String>> = BTreeMap::new();
    collect_variants(&file, &mut m);
    let total: usize = m.values().map(|v| v.len()).sum();
    let body: Vec<String> = m
        .iter()
        .map(|(k, v)| {
            let vs: Vec<String> = v.iter().map(|x| q(x)).collect();
            format!("{} [{}]", q(k), vs.join(" "))
        })
        .collect();
    println!(
        "{{:source {} :enums {} :tags {} :vocab {{{}}}}}",
        q(&path.to_string_lossy()),
        m.len(),
        total,
        body.join(" ")
    );
}

// ---------------------------------------------------------------- main

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    match args.first().map(|s| s.as_str()) {
        Some("-probe") => println!("{{:available? true}}"),
        Some("-vocab") => mode_vocab(args.get(1).map(|s| s.as_str())),
        Some("parse") => match args.get(1) {
            Some(p) => mode_parse(p),
            None => fail(":rustast/bad-args", "parse needs a file"),
        },
        Some("index") => match args.get(1) {
            Some(r) => mode_index(r),
            None => fail(":rustast/bad-args", "index needs a root"),
        },
        Some("refs") => match (args.get(1), args.get(2)) {
            (Some(r), Some(i)) => mode_refs(r, i),
            _ => fail(":rustast/bad-args", "refs needs a root and an id"),
        },
        _ => fail(
            ":rustast/bad-args",
            "usage: rustast -probe | -vocab [visit.rs] | parse <file> | index <root> | refs <root> <id>",
        ),
    }
}
