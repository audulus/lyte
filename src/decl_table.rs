use crate::*;
use std::cmp::Ordering;
use superslice::Ext;

/// Table of top level declarations.
///
/// Currently we're just using a sorted Vec.
/// In the future we could use a hash table.
#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub struct DeclTable {
    /// All declarations, sorted by name.
    pub decls: Vec<Decl>,

    /// For quickly finding enums which contain a case.
    /// This is for resolving .enum_case expressions.
    pub enum_cases: Vec<(Name, usize)>,
}

/// Comparison function to sort declarations by name.
fn decl_cmp(a: &Decl, b: &Decl) -> Ordering {
    a.name().cmp(&b.name())
}

impl DeclTable {
    pub fn new(mut decls: Vec<Decl>) -> Self {
        decls.sort_by(decl_cmp);

        let mut enum_cases = vec![];

        for (i, decl) in decls.iter().enumerate() {
            if let Decl::Enum { cases, .. } = decl {
                for case in cases {
                    enum_cases.push((*case, i))
                }
            }
        }

        enum_cases.sort();

        Self { decls, enum_cases }
    }

    /// Returns a slice of all decls which match name.
    pub fn find(&self, name: Name) -> &[Decl] {
        let range = self.decls.equal_range_by(|x| x.name().cmp(&name));
        &self.decls[range]
    }

    /// Looks up an entry point function by name.
    ///
    /// Entry points are optional: a name that doesn't resolve to a function
    /// yields None so backends can skip it. Deciding whether a missing entry
    /// point is an error is up to the client.
    ///
    /// Non-function decls sharing the name (a global, struct, etc.) are skipped
    /// rather than shadowing the function, since decls with equal names are
    /// ordered by source position.
    pub fn find_entry_point(&self, name: Name) -> Option<&FuncDecl> {
        self.entry_point_overloads(name).next()
    }

    /// Returns every function declared with the given name, ignoring non-function
    /// decls that happen to share it.
    pub fn entry_point_overloads(&self, name: Name) -> impl Iterator<Item = &FuncDecl> {
        self.find(name).iter().filter_map(|d| match d {
            Decl::Func(d) => Some(d),
            _ => None,
        })
    }

    /// Calls f for every enum containing a case named name.
    /// This is for resolving .enum_case expressions.
    pub fn find_enum(&self, name: Name, f: &mut impl FnMut(Name)) {
        let range = self.enum_cases.equal_range_by(|x| x.0.cmp(&name));
        for i in range {
            let decl_idx = self.enum_cases[i].1;
            if let Decl::Enum { name, .. } = self.decls[decl_idx] {
                f(name)
            }
        }
    }

    /// Returns all types for a declaration name.
    pub fn types(&self, name: Name) -> Vec<TypeID> {
        let sl = self.find(name);
        let mut alts = vec![];

        for d in sl {
            match d {
                Decl::Func(_) => {
                    alts.push(d.ty());
                }
                Decl::Global { .. } => {
                    alts.push(d.ty());
                }
                _ => (),
            }
        }

        alts
    }

    /// Returns all alternatives for a declaration name.
    pub fn alts(&self, name: Name) -> Vec<Alt> {
        let sl = self.find(name);
        let mut alts = vec![];

        for d in sl {
            match d {
                Decl::Func(FuncDecl { constraints, .. }) => {
                    let mut interfaces = vec![];
                    for c in constraints {
                        interfaces.push(AltInterface {
                            interface: c.interface_name,
                            typevars: c.typevars.iter().map(|name| typevar(name)).collect(),
                        })
                    }

                    alts.push(Alt {
                        ty: d.ty(),
                        interfaces,
                    });
                }
                Decl::Global { .. } => {
                    alts.push(Alt {
                        ty: d.ty(),
                        interfaces: vec![],
                    });
                }
                _ => (),
            }
        }

        alts
    }
}

#[cfg(test)]
mod tests {

    use super::*;

    #[test]
    fn test_sorted_decls() {
        let decls = vec![
            Decl::Global {
                name: Name::new("a".into()),
                typevars: vec![],
                ty: mk_type(Type::Void),
                loc: test_loc(),
                host_written: true,
            },
            Decl::Global {
                name: Name::new("b".into()),
                typevars: vec![],
                ty: mk_type(Type::Void),
                loc: test_loc(),
                host_written: true,
            },
            Decl::Global {
                name: Name::new("b".into()),
                typevars: vec![],
                ty: mk_type(Type::Void),
                loc: test_loc(),
                host_written: true,
            },
            Decl::Global {
                name: Name::new("c".into()),
                typevars: vec![],
                ty: mk_type(Type::Void),
                loc: test_loc(),
                host_written: true,
            },
        ];

        let sorted = DeclTable::new(decls);
        let d = sorted.find(Name::new("z".into()));
        assert_eq!(d.len(), 0);

        let d = sorted.find(Name::new("b".into()));
        assert_eq!(d.len(), 2);
        assert_eq!(d[0].name(), Name::new("b".into()));
        assert_eq!(d[1].name(), Name::new("b".into()));
    }
}
