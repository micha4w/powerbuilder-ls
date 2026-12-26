use core::str;
use std::{
    collections::{hash_map::Entry, HashMap},
    fs,
    io::Read,
    iter,
    sync::Arc,
};

use anyhow::Context;

use encoding_rs_io::DecodeReaderBytes;
use indexmap::IndexMap;
use tracing::{debug, error, info, info_span, warn};

use crate::{
    builder::{self, Builder, BuiltFile, FileMeta, ParsedFile},
    parser, tokenizer,
    types::*,
};

use super::{
    builtins::{Builtins, BuiltinsInner, BuiltinsParsed},
    types::*,
};
fn range_err(message: String, range: Range) -> Diagnostic {
    Diagnostic {
        range,
        severity: Severity::Error,
        message,
    }
}

fn pos_err(message: String, file_id: FileID, pos: Position) -> Diagnostic {
    range_err(message, Range::new_point(pos, file_id))
}

fn new_err_map(diag: Diagnostic) -> HashMap<FileID, Vec<Diagnostic>> {
    iter::once((diag.range.file_id.clone(), vec![diag])).collect()
}

fn xml_pos(pos: roxmltree::TextPos) -> Position {
    Position {
        line: pos.row - 1,
        column: pos.col - 1,
    }
}

fn xml_range(
    doc: &roxmltree::Document<'_>,
    file_id: FileID,
    range: std::ops::Range<usize>,
) -> Range {
    let start = doc.text_pos_at(range.start);
    let end = doc.text_pos_at(range.end);
    Range::new(xml_pos(start), xml_pos(end), file_id)
}

fn read_xml<'a>(
    content: &'a mut String,
    file_id: &FileID,
) -> Result<roxmltree::Document<'a>, Diagnostic> {
    let file = fs::File::open(file_id.path()).map_err(|err| {
        pos_err(
            format!("Failed to open file: {}", err),
            file_id.clone(),
            Position::default(),
        )
    })?;
    DecodeReaderBytes::new(file)
        .read_to_string(content)
        .map_err(|err| {
            pos_err(
                format!("Failed to read file: {}", err),
                file_id.clone(),
                Position::default(),
            )
        })?;
    let doc = roxmltree::Document::parse(content.as_str()).map_err(|err| {
        pos_err(
            format!("Failed to parse file: {}", err),
            file_id.clone(),
            xml_pos(err.pos()),
        )
    })?;

    Ok(doc)
}

#[derive(Debug)]
pub struct Project {
    pub application: FileID,
    pub libraries: Vec<(FileID, Vec<FileID>)>,
}

impl Project {
    fn new(folder: &FilePath, file: &str) -> Result<Project, Diagnostic> {
        let file_id = folder.join(file).into_id();
        let _e = info_span!("project.load", %file_id).entered();

        let mut content = String::new();
        let doc = read_xml(&mut content, &file_id).map_err(|errs| {
            error!(%file, "failed to read project");
            errs
        })?;

        let mut libraries = Vec::new();

        let Some(libs) = doc
            .root_element()
            .children()
            .find(|node| node.has_tag_name("Libraries"))
        else {
            return Err(range_err(
                ".pbproj Format Invalid (<Libraries> not found)".to_string(),
                xml_range(&doc, file_id, doc.root_element().range()),
            ));
        };

        // TODO(diagnostic): ...
        // let mut _errs = HashMap::new();
        for lib in libs.children().filter(roxmltree::Node::is_element) {
            if !lib.has_tag_name("Library") {
                warn!(tag = &doc.input_text()[lib.range()], "unkwon tag");
                // errs.push(Diagnostic {
                //     severity: Severity::Warning,
                //     message: format!("Ignoring unknown tag {}", &doc.input_text()[lib.range()],),
                //     range: xml_range(&doc, file_id.clone(), lib.range()),
                // });
                continue;
            }

            let Some(lib_path) = lib.attribute("Path") else {
                return Err(range_err(
                    ".pbproj Format Invalid (Path attribute missing)".to_string(),
                    xml_range(&doc, file_id, lib.range()),
                ));
            };

            let lib_path = lib_path.replace('\\', std::path::MAIN_SEPARATOR_STR);
            libraries.push((folder.join(&lib_path).into_id(), Vec::new()));
        }
        // if !_errs.is_empty() {
        //     return Err(_errs);
        // }

        let Some(entry_lib) = libs.attribute("AppEntry") else {
            return Err(range_err(
                ".pbproj Format Invalid ('AppEntry' attribute missing)".to_string(),
                xml_range(&doc, file_id, libs.range()),
            ));
        };
        let entry_lib = entry_lib.replace('\\', std::path::MAIN_SEPARATOR_STR);

        let Some(application) = doc
            .root_element()
            .children()
            .find(|node| node.has_tag_name("Application"))
        else {
            return Err(range_err(
                ".pbproj Format Invalid (<Application> not found)".to_string(),
                xml_range(&doc, file_id, doc.root_element().range()),
            ));
        };
        let Some(app_name) = application.attribute("Name") else {
            return Err(range_err(
                ".pbproj Format Invalid ('Name' attribute missing)".to_string(),
                xml_range(&doc, file_id, application.range()),
            ));
        };

        let app_path = (folder
            .join(&entry_lib)
            .join(&(app_name.to_string() + ".sra")))
        .into_id();

        info!(%app_path, "application file");

        Ok(Project {
            application: app_path,
            libraries,
        })
    }
}

#[derive(Debug)]
pub enum SolutionType {
    PbSln {
        solution: FileID,
        projects: IndexMap<FileID, Project>,
        /// Always exists inside projects
        default: FileID,
    },
    FailedPbSln(HashMap<FileID, Vec<Diagnostic>>),
    OneOff(Vec<FileID>),
}

#[derive(Debug)]
pub struct Solution {
    pub solution_type: SolutionType,

    pub files: HashMap<FileID, BuiltFile>,
    // TODO(globals): ...
    // pub global_functions: HashMap<IString, Url>,

    // TODO(perf): cache classes and variables by name
    pub builtins: Builtins,
    pub root: Option<FilePath>,
}

impl<'sol> Solution {
    pub fn new(root: Option<FilePath>) -> Solution {
        let solution_type = Self::parse_solution(root.clone());

        let builtins = Builtins::new(BuiltinsParsed::new(), |parsed| {
            let mut inner = BuiltinsInner::new();
            inner.load_enums();
            inner.load_classes(parsed);
            inner.load_functions(parsed);
            inner.load_events(parsed);
            inner
        });

        Solution {
            solution_type,
            files: HashMap::new(),
            builtins,
            root,
        }
    }

    pub fn parse_solution(root: Option<FilePath>) -> SolutionType {
        let _e = info_span!("solution.load", ?root).entered();

        let mut solution = None;
        let res = || -> anyhow::Result<_> {
            if let Some(folder) = &root {
                for file in std::fs::read_dir(folder.path())? {
                    let file = file?;
                    let path = file.path();
                    if path.extension().is_some_and(|ext| ext == "pbsln") {
                        if solution.is_some() {
                            warn!(
                                ignored = ?path,
                                "found another *.pbsln",
                            );
                        } else {
                            info!(
                                solution = ?path,
                                "found solution",
                            );
                            solution = Some(file.file_name());
                        }
                    }
                }
            }
            Ok(())
        }();
        if let Err(err) = res {
            error!(%err, "failed to look for pbsln");
        }

        if let (Some(solution), Some(folder)) = (solution, &root) {
            let mut content = String::new();
            let file_id = folder.join(&solution.to_string_lossy()).into_id();

            let doc = match read_xml(&mut content, &file_id).map_err(|errs| {
                error!(?solution, "failed to read solution");
                errs
            }) {
                Ok(d) => d,
                Err(err) => return SolutionType::FailedPbSln(new_err_map(err)),
            };

            let Some(projs) = doc
                .root_element()
                .children()
                .find(|node| node.has_tag_name("Projects"))
            else {
                return SolutionType::FailedPbSln(new_err_map(range_err(
                    ".pbsln Format Invalid (<Projects> not found)".to_string(),
                    xml_range(&doc, file_id, doc.root_element().range()),
                )));
            };

            let Some(default_path) = projs.attribute("Default") else {
                return SolutionType::FailedPbSln(new_err_map(range_err(
                    ".pbsln Format Invalid ('Default' attribute missing)".to_string(),
                    xml_range(&doc, file_id, projs.range()),
                )));
            };

            let default_path = default_path.replace('\\', std::path::MAIN_SEPARATOR_STR);
            let mut default_arc = None;

            info!(
                default = %default_path,
                "default project",
            );

            let mut errs = HashMap::<_, Vec<Diagnostic>>::new();
            let mut projects = IndexMap::new();
            for proj in projs.children().filter(roxmltree::Node::is_element) {
                if !proj.has_tag_name("Project") {
                    warn!(tag = &doc.input_text()[proj.range()], "unkwon tag");
                    // errs.push(Diagnostic {
                    //     severity: Severity::Warning,
                    //     message: format!(
                    //         "Ignoring unknown tag {}",
                    //         &doc.input_text()[proj.range()],
                    //     ),
                    //     range: xml_range(&doc, file_id.clone(), proj.range()),
                    // });
                    continue;
                }

                let Some(proj_path) = proj.attribute("Path") else {
                    return SolutionType::FailedPbSln(new_err_map(range_err(
                        ".pbsln Format Invalid ('Path' attribute missing)".to_string(),
                        xml_range(&doc, file_id, proj.range()),
                    )));
                };

                let proj_path = proj_path.replace('\\', std::path::MAIN_SEPARATOR_STR);

                match Project::new(&folder, &proj_path) {
                    Ok(project) => {
                        let proj_id = folder.join(&proj_path).into_id();

                        if proj_path.eq_ignore_ascii_case(&default_path) {
                            info!("default project found in list");
                            default_arc = Some(proj_id.clone());
                        }

                        projects.insert(proj_id, project);
                    }
                    Err(err) => {
                        errs.entry(err.range.file_id.clone()).or_default().push(err);
                        errs.entry(file_id.clone()).or_default().push(range_err(
                            "Project failed to load".to_string(),
                            xml_range(&doc, file_id.clone(), proj.range()),
                        ));
                    }
                };
            }
            if !errs.is_empty() {
                return SolutionType::FailedPbSln(errs);
            }

            let Some(default) = default_arc else {
                return SolutionType::FailedPbSln(new_err_map(range_err(
                    format!(
                        ".pbsln Format Invalid (No Project with Path = {})",
                        default_path
                    ),
                    xml_range(&doc, file_id, projs.range()),
                )));
            };

            SolutionType::PbSln {
                solution: file_id,
                projects,
                default,
            }
        } else {
            SolutionType::OneOff(Vec::new())
        }
    }

    fn reload_file(
        file_id: FileID,
        pending_changes: &mut HashMap<FileID, impl FnOnce(&mut FileMeta)>,
        old_files: &mut HashMap<FileID, BuiltFile>,
        new_files: &mut HashMap<FileID, BuiltFile>,
    ) -> anyhow::Result<()> {
        debug!(%file_id, "found file with pb extension");

        let file = if let Some(old_file) = old_files.remove(&file_id) {
            debug!("file already loaded, reusing");

            // TODO(proj): currently assuming no change happened except if it was opened in editor (so changes by scripts are ignored), do hashing or timesamping?
            if let Some(changes) = pending_changes.remove(&file_id) {
                let mut meta = old_file.into_owner().meta;
                changes(&mut meta);

                Builder::new().build_file_shallow(ParsedFile::new(meta.file_id, meta.content))
            } else {
                old_file
            }
        } else {
            let parse = ParsedFile::new_from_filesystem(file_id.clone())
                .with_context(|| format!("Failed to parse file: {}", file_id))?;
            Builder::new().build_file_shallow(parse)
        };

        new_files.insert(file_id.clone(), file);
        Ok(())
    }

    pub fn rebuilt(
        mut old: Solution,
        mut pending_changes: HashMap<FileID, impl FnOnce(&mut FileMeta)>,
    ) -> (Solution, Vec<anyhow::Error>) {
        let _e = info_span!("solution.rebuild").entered();

        let mut new = Solution {
            files: HashMap::new(),
            ..old
        };

        let mut errs = Vec::new();

        match &mut new.solution_type {
            SolutionType::PbSln {
                projects, default, ..
            } => {
                let proj = projects.get_mut(default).expect("checked in new()");
                for (lib, lib_files) in &mut proj.libraries {
                    lib_files.clear();

                    let res = || -> anyhow::Result<()> {
                        for file in std::fs::read_dir(lib.path())? {
                            let file_name = file?.file_name();
                            let name = file_name.to_string_lossy();
                            if !Self::is_path_source_file(&name) {
                                continue;
                            }

                            let file_id = lib.join(&name);
                            Self::reload_file(
                                file_id.clone(),
                                &mut pending_changes,
                                &mut old.files,
                                &mut new.files,
                            )?;
                            lib_files.push(file_id);
                        }
                        Ok(())
                    }();

                    if let Err(err) = res {
                        errs.push(err);
                    };
                }
            }
            SolutionType::OneOff(file_ids) => {
                for file_id in file_ids {
                    if !Self::is_path_source_file(file_id.uri().path()) {
                        continue;
                    }

                    let res = Self::reload_file(
                        file_id.clone(),
                        &mut pending_changes,
                        &mut old.files,
                        &mut new.files,
                    );
                    if let Err(err) = res {
                        errs.push(err);
                    }
                }
            }
            SolutionType::FailedPbSln(_) => {}
        };

        (new, errs)
    }

    pub fn open_file(&mut self, file_id: &FileID) -> anyhow::Result<()> {
        let file = match self.files.entry(file_id.clone()) {
            Entry::Occupied(file) => file.into_mut(),
            Entry::Vacant(entry) => {
                let SolutionType::OneOff(file_ids) = &mut self.solution_type else {
                    info!(%file_id, "file not part of pbsln");
                    return Ok(());
                };

                file_ids.push(file_id.clone());

                let parse = ParsedFile::new_from_filesystem(file_id.clone())
                    .with_context(|| format!("Failed to parse file: {}", file_id))?;
                let file = Builder::new().build_file_shallow(parse);
                entry.insert(file)
            }
        };

        Builder::new().build_file_bodies(file);
        Ok(())
    }

    pub fn builtins(&self) -> &BuiltinsInner<'_> {
        self.builtins.borrow_dependent()
    }

    pub fn application(&self) -> Option<&BuiltFile> {
        match &self.solution_type {
            SolutionType::PbSln {
                projects, default, ..
            } => {
                let proj = projects.get(default)?;
                self.files.get(&proj.application)
            }
            SolutionType::OneOff(_) => None,
            SolutionType::FailedPbSln(_) => None,
        }
    }

    pub fn files_iter(&self) -> impl Iterator<Item = &BuiltFile> {
        let uris: Box<dyn Iterator<Item = _>> = match &self.solution_type {
            SolutionType::PbSln {
                projects, default, ..
            } => Box::new(
                projects
                    .get(default)
                    .into_iter()
                    .flat_map(|proj| proj.libraries.iter())
                    .flat_map(|(_, urls)| urls.iter()),
            ),
            SolutionType::OneOff(urls) => Box::new(urls.iter()),
            SolutionType::FailedPbSln(_) => Box::new(iter::empty()),
        };

        uris.filter_map(|url| self.files.get(url))
    }

    pub fn get_file_for_class(
        &self,
        class: &IString,
    ) -> Option<(&BuiltFile, &Arc<builder::Class<'_>>)> {
        for file in self.files_iter() {
            if let Some(class) = file.inner().classes.get(class) {
                return Some((file, class));
            }
        }

        None
    }

    pub fn builtin_class(&self, name: &'static str) -> ClassRef<'_> {
        ClassRef::builtin(
            self.builtins
                .borrow_dependent()
                .classes
                .get(&(name.into()))
                .expect(&format!("No builtin class with name {}", name)),
        )
    }

    /// Returns Found::No if one of classes in the chain could not be found
    pub fn inherits_from(&self, child: &ClassRef<'_>, ancestor: &ClassRef<'_>) -> Found<bool> {
        if Arc::ptr_eq(child.class, ancestor.class) {
            return Found::Yes(true);
        }

        let Some(base) = child.class.base() else {
            return Found::Yes(false);
        };

        match self.find_class(child.file, &(&base).into()) {
            Found::Yes(parent) => self.inherits_from(&parent, &ancestor),
            Found::No => Found::No,
        }
    }

    pub fn get_parent(&'sol self, class_ref: ClassRef<'sol>) -> Option<ClassRef<'sol>> {
        if let Some(within) = class_ref.class.within() {
            if let Found::Yes(class) = self.find_class(class_ref.file, &(&within).into()) {
                return Some(class);
            }
        } else {
            let window = self.builtin_class("windowobject");
            if let Found::Yes(true) = self.inherits_from(&class_ref, &window) {
                return Some(window);
            }
        }

        None
    }

    pub fn get_access_for(
        &self,
        accessor: ClassRef<'_>,
        accessed: ClassRef<'_>,
    ) -> tokenizer::AccessType {
        if Arc::ptr_eq(accessor.class, accessed.class) {
            tokenizer::AccessType::PRIVATE
        } else if self.inherits_from(&accessor, &accessed).unwrap_or(false) {
            tokenizer::AccessType::PROTECTED
        } else {
            tokenizer::AccessType::PUBLIC
        }
    }

    pub fn find_class(
        &'sol self,
        current_file: Option<&'sol BuiltFile>,
        id: &Grouped<IString>,
    ) -> Found<ClassRef<'sol>> {
        if let Some(file) = current_file {
            if let Some(class) = file.inner().classes.get(&id.name) {
                if class.within().map(|w| w.name.into()) == id.group {
                    return Found::Yes(ClassRef::new(file, class));
                }
            }
        }

        if let Some((file, class)) = self.get_file_for_class(id.group.as_ref().unwrap_or(&id.name))
        {
            return Found::Yes(ClassRef::new(file, class));
        }

        // TODO(enums): ...
        // if let Some(en) = self.builtins.borrow_dependent().enums.get(&id.name) {
        //     return Found::Yes(ClassRef::Enum(en));
        // }

        if let Some(class) = self.builtins.borrow_dependent().classes.get(&id.name) {
            return Found::Yes(ClassRef::builtin(class));
        }

        Found::No
    }

    pub fn event_types(
        &'sol self,
        class_ref: Option<ClassRef<'sol>>,
        event: &'sol builder::EventHeader<'sol>,
    ) -> Found<(
        &'sol Option<builder::DataType<'sol>>,
        &'sol Vec<Arc<builder::Variable<'sol>>>,
        &'sol Vec<builder::DataType<'sol>>,
    )> {
        if let Some((ret, args, throws)) = &event.user_types {
            return Found::Yes((&ret, &args, &throws));
        }

        static EMPTY: Vec<builder::DataType<'_>> = Vec::new();

        match &event.parsed.event_type {
            parser::EventType::User(..) => unreachable!(),
            parser::EventType::System(pbm) => self
                .builtins()
                .events
                .get(&pbm.into())
                .map_or(Found::No, |sys| {
                    Found::Yes((&sys.returns, &sys.arguments, &EMPTY))
                }),
            parser::EventType::DeclaredElseWhere => {
                let Some(fc) = class_ref else {
                    return Found::No;
                };

                let Some(base) = fc.class.base() else {
                    return Found::No;
                };

                match self.find_class(fc.file, &(&base).into()) {
                    Found::Yes(parent) => {
                        if let Some(ev) = fc.class.events.get(&event.iname()) {
                            return self.event_types(Some(parent), ev.header());
                        }

                        self.event_types(Some(parent), &event)
                    }
                    Found::No => Found::No,
                }
            }
        }
    }

    pub fn is_path_source_file(path: &str) -> bool {
        matches!(
            path.rsplit_once("."),
            Some((
                _,
                "sru" | "srd" | "srm" | "srw" | "srs" | "srf" | "sra" | "srp" | "srj" | "srq"
            ))
        )
    }

    pub fn is_path_project_file(path: &str) -> bool {
        matches!(path.rsplit_once("."), Some((_, "pbsln" | "pbproj")))
    }
}
