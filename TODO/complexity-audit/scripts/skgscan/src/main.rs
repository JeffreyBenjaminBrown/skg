// skgscan: list the items of a Rust source tree and the names each
// function body refers to, for a name-resolved call graph built in
// Python (callgraph.py).
//
// Usage: skgscan ROOT_DIR > items.tsv
// Every .rs file under ROOT_DIR is parsed with syn (full). Output rows:
//   FILE  path  module_path  parse_ok
//   ITEM  path  start  end  kind  qualname  is_test  parent_qualname  stmts
//   REF   caller_qualname  refkind  text
//   USE   path  module_path  alias  full_path
// kind: fn | method | struct | enum | union | type | const | static |
//       trait | impl | mod | use | macro_rules | macro_call | other
// refkind: call (a path called: 'f(..)', 'T::f(..)'), path (a path used
//   as a value, e.g. passed as a function), method ('.f(..)'),
//   macro ('m!'), type (a type path in a signature or body).
// is_test: under #[cfg(test)] (not cfg(not(test))) or #[test].
// stmts: number of syn::Stmt inside the item (recursive), a unit the
//   code's line-spending style does not inflate.
use proc_macro2::Span;
use quote::ToTokens;
use std::fs;
use std::path::{Path, PathBuf};
use syn::spanned::Spanned;
use syn::visit::{self, Visit};

fn is_test_attr(attrs: &[syn::Attribute]) -> bool {
  for a in attrs {
    let s: String = a.meta.to_token_stream().to_string().replace(' ', "");
    if s == "test" || s.ends_with("::test") { return true; }
    if s.starts_with("cfg(") && s.contains("test") && !s.contains("not(") { return true; }
  }
  false
}

fn type_name(t: &syn::Type) -> String {
  match t {
    syn::Type::Path(p) => p.path.segments.last().map(|s| s.ident.to_string()).unwrap_or_default(),
    syn::Type::Reference(r) => type_name(&r.elem),
    _ => t.to_token_stream().to_string().replace(' ', ""),
  }
}

fn path_text(p: &syn::Path) -> String {
  p.segments.iter().map(|s| s.ident.to_string()).collect::<Vec<_>>().join("::")
}

struct Scan<'a> {
  file: &'a str,
  module: String,
  stack: Vec<String>,   // enclosing item qualnames
  impl_self: Vec<String>,
  test_depth: usize,
  out: &'a mut Vec<String>,
  stmt_counts: Vec<usize>,
}

impl<'a> Scan<'a> {
  fn qual(&self, name: &str) -> String {
    match self.impl_self.last() {
      Some(t) if !t.is_empty() => format!("{}::{}::{}", self.module, t, name),
      _ => format!("{}::{}", self.module, name),
    }
  }
  fn caller(&self) -> String { self.stack.last().cloned().unwrap_or_else(|| self.module.clone()) }
  fn item<F: FnOnce(&mut Self)>(&mut self, span: Span, kind: &str, qual: String, test: bool, inner: F) {
    let start = span.start().line;
    let end = span.end().line;
    let is_test = test || self.test_depth > 0;
    if is_test { self.test_depth += 1; }
    let parent = self.stack.last().cloned().unwrap_or_default();
    self.stack.push(qual.clone());
    self.stmt_counts.push(0);
    let idx = self.out.len();
    self.out.push(String::new());
    inner(self);
    let stmts = self.stmt_counts.pop().unwrap();
    if let Some(top) = self.stmt_counts.last_mut() { *top += stmts; }
    self.stack.pop();
    if is_test { self.test_depth -= 1; }
    self.out[idx] = format!("ITEM\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}",
      self.file, start, end, kind, qual, is_test as u8, parent, stmts);
  }
  fn reference(&mut self, kind: &str, text: String) {
    let c = self.caller();
    self.out.push(format!("REF\t{}\t{}\t{}", c, kind, text));
  }
}

fn flatten_use(tree: &syn::UseTree, prefix: &str, out: &mut Vec<(String, String)>) {
  match tree {
    syn::UseTree::Path(p) => flatten_use(&p.tree, &format!("{}{}::", prefix, p.ident), out),
    syn::UseTree::Name(n) => out.push((n.ident.to_string(), format!("{}{}", prefix, n.ident))),
    syn::UseTree::Rename(r) => out.push((r.rename.to_string(), format!("{}{}", prefix, r.ident))),
    syn::UseTree::Glob(_) => out.push(("*".into(), format!("{}*", prefix))),
    syn::UseTree::Group(g) => for t in &g.items { flatten_use(t, prefix, out) },
  }
}

impl<'a, 'ast> Visit<'ast> for Scan<'a> {
  fn visit_item_fn(&mut self, i: &'ast syn::ItemFn) {
    let q = self.qual(&i.sig.ident.to_string());
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "fn", q, t, |s| visit::visit_item_fn(s, i));
  }
  fn visit_impl_item_fn(&mut self, i: &'ast syn::ImplItemFn) {
    let q = self.qual(&i.sig.ident.to_string());
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "method", q, t, |s| visit::visit_impl_item_fn(s, i));
  }
  fn visit_trait_item_fn(&mut self, i: &'ast syn::TraitItemFn) {
    let q = self.qual(&i.sig.ident.to_string());
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "method", q, t, |s| visit::visit_trait_item_fn(s, i));
  }
  fn visit_item_struct(&mut self, i: &'ast syn::ItemStruct) {
    let q = format!("{}::{}", self.module, i.ident);
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "struct", q, t, |s| visit::visit_item_struct(s, i));
  }
  fn visit_item_enum(&mut self, i: &'ast syn::ItemEnum) {
    let q = format!("{}::{}", self.module, i.ident);
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "enum", q, t, |s| visit::visit_item_enum(s, i));
  }
  fn visit_item_union(&mut self, i: &'ast syn::ItemUnion) {
    let q = format!("{}::{}", self.module, i.ident);
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "union", q, t, |s| visit::visit_item_union(s, i));
  }
  fn visit_item_type(&mut self, i: &'ast syn::ItemType) {
    let q = format!("{}::{}", self.module, i.ident);
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "type", q, t, |s| visit::visit_item_type(s, i));
  }
  fn visit_item_const(&mut self, i: &'ast syn::ItemConst) {
    let q = self.qual(&i.ident.to_string());
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "const", q, t, |s| visit::visit_item_const(s, i));
  }
  fn visit_impl_item_const(&mut self, i: &'ast syn::ImplItemConst) {
    let q = self.qual(&i.ident.to_string());
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "const", q, t, |s| visit::visit_impl_item_const(s, i));
  }
  fn visit_item_static(&mut self, i: &'ast syn::ItemStatic) {
    let q = format!("{}::{}", self.module, i.ident);
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "static", q, t, |s| visit::visit_item_static(s, i));
  }
  fn visit_item_trait(&mut self, i: &'ast syn::ItemTrait) {
    let q = format!("{}::{}", self.module, i.ident);
    let t = is_test_attr(&i.attrs);
    let name = i.ident.to_string();
    self.item(i.span(), "trait", q, t, |s| {
      s.impl_self.push(name);
      visit::visit_item_trait(s, i);
      s.impl_self.pop(); });
  }
  fn visit_item_impl(&mut self, i: &'ast syn::ItemImpl) {
    let selfname = type_name(&i.self_ty);
    let traitname = i.trait_.as_ref().map(|(_, p, _)| path_text(p)).unwrap_or_default();
    let q = format!("{}::impl {}{}", self.module,
      if traitname.is_empty() { String::new() } else { format!("{} for ", traitname) }, selfname);
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), "impl", q, t, |s| {
      s.reference("type", selfname.clone());
      if !traitname.is_empty() { s.reference("type", traitname.clone()); }
      s.impl_self.push(selfname.clone());
      visit::visit_item_impl(s, i);
      s.impl_self.pop(); });
  }
  fn visit_item_mod(&mut self, i: &'ast syn::ItemMod) {
    let q = format!("{}::{}", self.module, i.ident);
    let t = is_test_attr(&i.attrs);
    if i.content.is_none() {
      self.item(i.span(), "mod", q, t, |_| {});
      return; }
    let saved = self.module.clone();
    self.item(i.span(), "mod", q.clone(), t, |s| {
      s.module = q.clone();
      visit::visit_item_mod(s, i);
      s.module = saved.clone(); });
  }
  fn visit_item_use(&mut self, i: &'ast syn::ItemUse) {
    let q = format!("{}::use@{}", self.module, i.span().start().line);
    let t = is_test_attr(&i.attrs);
    let mut v = Vec::new();
    flatten_use(&i.tree, "", &mut v);
    for (alias, full) in v {
      self.out.push(format!("USE\t{}\t{}\t{}\t{}", self.file, self.module, alias, full)); }
    self.item(i.span(), "use", q, t, |_| {});
  }
  fn visit_item_macro(&mut self, i: &'ast syn::ItemMacro) {
    let name = i.ident.as_ref().map(|x| x.to_string())
      .unwrap_or_else(|| format!("{}!@{}", path_text(&i.mac.path), i.span().start().line));
    let kind = if i.ident.is_some() { "macro_rules" } else { "macro_call" };
    let q = format!("{}::{}", self.module, name);
    let t = is_test_attr(&i.attrs);
    self.item(i.span(), kind, q, t, |s| {
      // a macro body is opaque to syn; record the identifiers it names
      for tt in i.mac.tokens.clone() {
        if let proc_macro2::TokenTree::Ident(id) = tt { s.reference("path", id.to_string()); } } });
  }
  fn visit_stmt(&mut self, s: &'ast syn::Stmt) {
    if let Some(top) = self.stmt_counts.last_mut() { *top += 1; }
    visit::visit_stmt(self, s);
  }
  fn visit_expr_call(&mut self, e: &'ast syn::ExprCall) {
    if let syn::Expr::Path(p) = &*e.func {
      self.reference("call", path_text(&p.path));
      for a in &e.args { self.visit_expr(a); }
      return; }
    visit::visit_expr_call(self, e);
  }
  fn visit_expr_path(&mut self, e: &'ast syn::ExprPath) {
    self.reference("path", path_text(&e.path));
    visit::visit_expr_path(self, e);
  }
  fn visit_expr_method_call(&mut self, e: &'ast syn::ExprMethodCall) {
    self.reference("method", e.method.to_string());
    visit::visit_expr_method_call(self, e);
  }
  fn visit_macro(&mut self, m: &'ast syn::Macro) {
    self.reference("macro", path_text(&m.path));
    // try to see inside format-like and vec-like macros
    if let Ok(args) = m.parse_body_with(
        syn::punctuated::Punctuated::<syn::Expr, syn::Token![,]>::parse_terminated) {
      for a in &args { self.visit_expr(a); }
    } else if let Ok(b) = m.parse_body_with(syn::Block::parse_within) {
      for s in &b { self.visit_stmt(s); }
    } else {
      for tt in m.tokens.clone() {
        if let proc_macro2::TokenTree::Ident(id) = tt { self.reference("path", id.to_string()); } } }
  }
  fn visit_type_path(&mut self, t: &'ast syn::TypePath) {
    self.reference("type", path_text(&t.path));
    visit::visit_type_path(self, t);
  }
  fn visit_pat_tuple_struct(&mut self, p: &'ast syn::PatTupleStruct) {
    self.reference("path", path_text(&p.path));
    visit::visit_pat_tuple_struct(self, p);
  }
  fn visit_pat_struct(&mut self, p: &'ast syn::PatStruct) {
    self.reference("type", path_text(&p.path));
    visit::visit_pat_struct(self, p);
  }
  fn visit_expr_struct(&mut self, e: &'ast syn::ExprStruct) {
    self.reference("type", path_text(&e.path));
    visit::visit_expr_struct(self, e);
  }
}

fn walk(dir: &Path, acc: &mut Vec<PathBuf>) {
  let mut es: Vec<_> = fs::read_dir(dir).unwrap().flatten().map(|e| e.path()).collect();
  es.sort();
  for p in es {
    if p.is_dir() { walk(&p, acc); }
    else if p.extension().map(|e| e == "rs").unwrap_or(false) { acc.push(p); } }
}

fn main() {
  let root = PathBuf::from(std::env::args().nth(1).expect("ROOT_DIR"));
  let mut files = Vec::new();
  walk(&root, &mut files);
  let mut out: Vec<String> = Vec::new();
  for f in files {
    let rel = f.strip_prefix(root.parent().unwrap_or(Path::new("."))).unwrap().to_string_lossy().to_string();
    let inside = f.strip_prefix(&root).unwrap().to_string_lossy().to_string();
    let mut parts: Vec<String> = inside.trim_end_matches(".rs").split('/').map(String::from).collect();
    if parts.last().map(|s| s == "mod").unwrap_or(false) { parts.pop(); }
    let module = if parts == ["lib"] { "crate".to_string() }
      else if parts == ["main"] { "main".to_string() }
      else { format!("crate::{}", parts.join("::")) };
    let src = fs::read_to_string(&f).unwrap();
    match syn::parse_file(&src) {
      Ok(file) => {
        out.push(format!("FILE\t{}\t{}\t1", rel, module));
        let mut s = Scan { file: &rel, module: module.clone(), stack: vec![], impl_self: vec![],
                           test_depth: 0, out: &mut out, stmt_counts: vec![] };
        s.visit_file(&file);
      }
      Err(e) => {
        out.push(format!("FILE\t{}\t{}\t0", rel, module));
        eprintln!("parse error {}: {}", rel, e);
      }
    }
  }
  for l in out { println!("{}", l); }
}
