/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::fmt;

use eetf::Term;
use elp_syntax::SmolStr;
use fxhash::FxHashMap;
use fxhash::FxHashSet;

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub enum TestDef {
    TestName(SmolStr),
    GroupName(SmolStr),
    GroupDef(SmolStr, Vec<TestDef>),
}

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub struct GroupDef {
    pub name: SmolStr,
    pub content: Vec<TestDef>,
}

#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq)]
pub struct NotAList;

impl fmt::Display for NotAList {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "Common Test callback did not return a list")
    }
}

#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq)]
pub struct NotATestDefinition;

impl fmt::Display for NotATestDefinition {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "Common Test entry is not a test definition")
    }
}

#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq)]
pub enum GroupError {
    Definition,
    Content,
    ContentEntry,
}

impl fmt::Display for GroupError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "Common Test group conversion failed with {self:?}")
    }
}

/// The index of the child to take at each level, outermost first.
pub type TermPath = Vec<usize>;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DroppedEntry<E> {
    pub error: E,
    pub path: TermPath,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Lenient<T, E> {
    pub value: T,
    pub dropped: Vec<DroppedEntry<E>>,
}

impl<T, E> Lenient<T, E> {
    fn complete(value: T) -> Self {
        Lenient {
            value,
            dropped: Vec::new(),
        }
    }

    fn map<U>(self, f: impl FnOnce(T) -> U) -> Lenient<U, E> {
        Lenient {
            value: f(self.value),
            dropped: self.dropped,
        }
    }

    /// Applied once per level as the recursion unwinds, innermost first.
    fn under(mut self, index: usize) -> Self {
        for entry in &mut self.dropped {
            entry.path.insert(0, index);
        }
        self
    }

    fn from_elements(
        elements: &[Term],
        mut parse: impl FnMut(&Term) -> Result<Lenient<T, E>, E>,
    ) -> Lenient<Vec<T>, E> {
        let mut value = Vec::new();
        let mut dropped = Vec::new();
        for (index, element) in elements.iter().enumerate() {
            match parse(element) {
                Ok(parsed) => {
                    let parsed = parsed.under(index);
                    dropped.extend(parsed.dropped);
                    value.push(parsed.value);
                }
                Err(error) => dropped.push(DroppedEntry {
                    error,
                    path: vec![index],
                }),
            }
        }
        Lenient { value, dropped }
    }
}

pub fn all(term: &Term) -> Result<Lenient<FxHashSet<TestDef>, NotATestDefinition>, NotAList> {
    match term {
        Term::List(list) => Ok(Lenient::from_elements(&list.elements, |td| {
            parse_test_definition(td).map(Lenient::complete)
        })
        .map(|test_defs| test_defs.into_iter().collect())),
        _ => Err(NotAList),
    }
}

pub fn parse_test_definition(term: &Term) -> Result<TestDef, NotATestDefinition> {
    match term {
        Term::Atom(testcase) => Ok(TestDef::TestName(testcase.name.clone().into())),
        Term::Tuple(tuple) => match &tuple.elements[..] {
            [Term::Atom(label), Term::Atom(group)] if label.name == "group" => {
                Ok(TestDef::GroupName(group.name.clone().into()))
            }
            [Term::Atom(label), Term::Atom(group), _properties] if label.name == "group" => {
                Ok(TestDef::GroupName(group.name.clone().into()))
            }
            [Term::Atom(label), Term::Atom(testcase), _properties] if label.name == "testcase" => {
                Ok(TestDef::TestName(testcase.name.clone().into()))
            }
            [
                Term::Atom(label),
                Term::Atom(group),
                _properties,
                _sub_properties,
            ] if label.name == "group" => Ok(TestDef::GroupName(group.name.clone().into())),
            _ => Err(NotATestDefinition),
        },
        _ => Err(NotATestDefinition),
    }
}

pub fn groups(term: &Term) -> Result<Lenient<FxHashMap<SmolStr, GroupDef>, GroupError>, NotAList> {
    match term {
        Term::List(list) => Ok(Lenient::from_elements(&list.elements, parse_group).map(
            |group_defs| {
                group_defs
                    .into_iter()
                    .map(|gd| (gd.name.clone(), gd))
                    .collect()
            },
        )),
        _ => Err(NotAList),
    }
}

pub fn parse_group(term: &Term) -> Result<Lenient<GroupDef, GroupError>, GroupError> {
    match term {
        Term::Tuple(tuple) => match &tuple.elements[..] {
            [Term::Atom(group), group_content] => group_def(group, group_content, 1),
            [Term::Atom(group), _properties, group_content] => group_def(group, group_content, 2),
            _ => Err(GroupError::Definition),
        },
        _ => Err(GroupError::Definition),
    }
}

fn group_def(
    group: &eetf::Atom,
    group_content: &Term,
    content_index: usize,
) -> Result<Lenient<GroupDef, GroupError>, GroupError> {
    Ok(parse_group_content(group_content)?
        .under(content_index)
        .map(|content| GroupDef {
            name: group.name.clone().into(),
            content,
        }))
}

pub fn parse_group_content(term: &Term) -> Result<Lenient<Vec<TestDef>, GroupError>, GroupError> {
    match term {
        Term::List(list) => Ok(Lenient::from_elements(
            &list.elements,
            parse_group_content_entry,
        )),
        _ => Err(GroupError::Content),
    }
}

pub fn parse_group_content_entry(term: &Term) -> Result<Lenient<TestDef, GroupError>, GroupError> {
    match term {
        Term::Atom(testcase) => Ok(Lenient::complete(TestDef::TestName(
            testcase.name.clone().into(),
        ))),
        Term::Tuple(tuple) => match &tuple.elements[..] {
            [Term::Atom(label), Term::Atom(group)] if label.name == "group" => Ok(
                Lenient::complete(TestDef::GroupName(group.name.clone().into())),
            ),
            // `ct_groups:find/7` reads `{Name, Tests}` as `{Name, [], Tests}`.
            [Term::Atom(group), group_content @ Term::List(_)] => {
                nested_group_def(group, group_content, 1)
            }
            [Term::Atom(group), _properties, group_content] => {
                nested_group_def(group, group_content, 2)
            }
            _ => Err(GroupError::ContentEntry),
        },
        _ => Err(GroupError::ContentEntry),
    }
}

fn nested_group_def(
    group: &eetf::Atom,
    group_content: &Term,
    content_index: usize,
) -> Result<Lenient<TestDef, GroupError>, GroupError> {
    Ok(parse_group_content(group_content)?
        .under(content_index)
        .map(|content| TestDef::GroupDef(group.name.clone().into(), content)))
}

#[cfg(test)]
mod tests {
    use elp_base_db::assert_eq_expected;

    use super::*;

    fn atom(name: &str) -> Term {
        eetf::Atom::from(name).into()
    }

    fn tuple(elements: Vec<Term>) -> Term {
        eetf::Tuple::from(elements).into()
    }

    fn list(elements: Vec<Term>) -> Term {
        eetf::List::from(elements).into()
    }

    fn test_name(name: &str) -> TestDef {
        TestDef::TestName(name.into())
    }

    fn dropped<E>(error: E, path: TermPath) -> DroppedEntry<E> {
        DroppedEntry { error, path }
    }

    /// `all` is a set and `groups` a map, so sort for a stable expectation.
    fn into_test_defs(
        all: Lenient<FxHashSet<TestDef>, NotATestDefinition>,
    ) -> Lenient<Vec<TestDef>, NotATestDefinition> {
        all.map(|all| {
            let mut test_defs: Vec<_> = all.into_iter().collect();
            test_defs.sort_by_key(|test_def| format!("{test_def:?}"));
            test_defs
        })
    }

    fn into_group_defs(
        groups: Lenient<FxHashMap<SmolStr, GroupDef>, GroupError>,
    ) -> Lenient<Vec<GroupDef>, GroupError> {
        groups.map(|groups| {
            let mut group_defs: Vec<_> = groups.into_values().collect();
            group_defs.sort_by(|left, right| left.name.cmp(&right.name));
            group_defs
        })
    }

    #[test]
    fn nested_group_without_properties_is_a_group_definition() {
        let expected = Ok(Lenient::complete(TestDef::GroupDef(
            "header".into(),
            vec![test_name("test_oneway"), test_name("test_rsocket")],
        )));
        assert_eq_expected!(
            expected,
            parse_group_content_entry(&tuple(vec![
                atom("header"),
                list(vec![atom("test_oneway"), atom("test_rsocket")]),
            ]))
        );
    }

    #[test]
    fn nested_group_with_properties_is_a_group_definition() {
        let expected = Ok(Lenient::complete(TestDef::GroupDef(
            "header".into(),
            vec![test_name("test_oneway")],
        )));
        assert_eq_expected!(
            expected,
            parse_group_content_entry(&tuple(vec![
                atom("header"),
                list(vec![atom("parallel")]),
                list(vec![atom("test_oneway")]),
            ]))
        );
    }

    #[test]
    fn group_reference_is_not_a_group_definition() {
        let expected = Ok(Lenient::complete(TestDef::GroupName("header".into())));
        assert_eq_expected!(
            expected,
            parse_group_content_entry(&tuple(vec![atom("group"), atom("header")]))
        );
    }

    #[test]
    fn external_testcase_reference_is_not_a_group_definition() {
        let expected = Err(GroupError::ContentEntry);
        assert_eq_expected!(
            expected,
            parse_group_content_entry(&tuple(vec![atom("other_SUITE"), atom("a_test")]))
        );
    }

    #[test]
    fn groups_callback_accepts_a_nested_group_without_properties() {
        // groups() -> [{tracer, [{header, [test_oneway]}]}].
        let term = list(vec![tuple(vec![
            atom("tracer"),
            list(vec![tuple(vec![
                atom("header"),
                list(vec![atom("test_oneway")]),
            ])]),
        ])]);
        let expected = Ok(Lenient::complete(vec![GroupDef {
            name: "tracer".into(),
            content: vec![TestDef::GroupDef(
                "header".into(),
                vec![test_name("test_oneway")],
            )],
        }]));
        assert_eq_expected!(expected, groups(&term).map(into_group_defs));
    }

    #[test]
    fn all_callback_drops_an_entry_it_cannot_convert() {
        // all() -> [a, {b, c, d, e}].
        let term = list(vec![
            atom("a"),
            tuple(vec![atom("b"), atom("c"), atom("d"), atom("e")]),
        ]);
        let expected = Ok(Lenient {
            value: vec![test_name("a")],
            dropped: vec![dropped(NotATestDefinition, vec![1])],
        });
        assert_eq_expected!(expected, all(&term).map(into_test_defs));
    }

    #[test]
    fn groups_callback_drops_a_bare_atom() {
        // groups() -> [not_a_group, {tracer, [], [test_oneway]}].
        let term = list(vec![
            atom("not_a_group"),
            tuple(vec![
                atom("tracer"),
                list(vec![]),
                list(vec![atom("test_oneway")]),
            ]),
        ]);
        let expected = Ok(Lenient {
            value: vec![GroupDef {
                name: "tracer".into(),
                content: vec![test_name("test_oneway")],
            }],
            dropped: vec![dropped(GroupError::Definition, vec![0])],
        });
        assert_eq_expected!(expected, groups(&term).map(into_group_defs));
    }

    #[test]
    fn groups_callback_drops_a_group_whose_content_is_not_a_list() {
        // groups() -> [{tracer, [], not_a_list}].
        let term = list(vec![tuple(vec![
            atom("tracer"),
            list(vec![]),
            atom("not_a_list"),
        ])]);
        let expected = Ok(Lenient {
            value: vec![],
            dropped: vec![dropped(GroupError::Content, vec![0])],
        });
        assert_eq_expected!(expected, groups(&term).map(into_group_defs));
    }

    #[test]
    fn group_content_drops_an_entry_it_cannot_convert() {
        // groups() -> [{tracer, [], [test_oneway, {a, b, c, d}]}].
        let term = list(vec![tuple(vec![
            atom("tracer"),
            list(vec![]),
            list(vec![
                atom("test_oneway"),
                tuple(vec![atom("a"), atom("b"), atom("c"), atom("d")]),
            ]),
        ])]);
        let expected = Ok(Lenient {
            value: vec![GroupDef {
                name: "tracer".into(),
                content: vec![test_name("test_oneway")],
            }],
            dropped: vec![dropped(GroupError::ContentEntry, vec![0, 2, 1])],
        });
        assert_eq_expected!(expected, groups(&term).map(into_group_defs));
    }

    #[test]
    fn group_without_properties_locates_a_dropped_entry_one_element_earlier() {
        // groups() -> [{tracer, [test_oneway, {a, b, c, d}]}].
        let term = list(vec![tuple(vec![
            atom("tracer"),
            list(vec![
                atom("test_oneway"),
                tuple(vec![atom("a"), atom("b"), atom("c"), atom("d")]),
            ]),
        ])]);
        let expected = Ok(Lenient {
            value: vec![GroupDef {
                name: "tracer".into(),
                content: vec![test_name("test_oneway")],
            }],
            dropped: vec![dropped(GroupError::ContentEntry, vec![0, 1, 1])],
        });
        assert_eq_expected!(expected, groups(&term).map(into_group_defs));
    }

    #[test]
    fn nested_group_content_locates_a_dropped_entry() {
        // groups() -> [{tracer, [], [{header, [], [test_oneway, {a, b, c, d}]}]}].
        let term = list(vec![tuple(vec![
            atom("tracer"),
            list(vec![]),
            list(vec![tuple(vec![
                atom("header"),
                list(vec![]),
                list(vec![
                    atom("test_oneway"),
                    tuple(vec![atom("a"), atom("b"), atom("c"), atom("d")]),
                ]),
            ])]),
        ])]);
        let expected = Ok(Lenient {
            value: vec![GroupDef {
                name: "tracer".into(),
                content: vec![TestDef::GroupDef(
                    "header".into(),
                    vec![test_name("test_oneway")],
                )],
            }],
            dropped: vec![dropped(GroupError::ContentEntry, vec![0, 2, 0, 2, 1])],
        });
        assert_eq_expected!(expected, groups(&term).map(into_group_defs));
    }

    #[test]
    fn several_dropped_entries_are_all_located() {
        // all() -> [{a, b, c, d}, ok_test, {e, f, g, h}].
        let term = list(vec![
            tuple(vec![atom("a"), atom("b"), atom("c"), atom("d")]),
            atom("ok_test"),
            tuple(vec![atom("e"), atom("f"), atom("g"), atom("h")]),
        ]);
        let expected = Ok(Lenient {
            value: vec![test_name("ok_test")],
            dropped: vec![
                dropped(NotATestDefinition, vec![0]),
                dropped(NotATestDefinition, vec![2]),
            ],
        });
        assert_eq_expected!(expected, all(&term).map(into_test_defs));
    }

    #[test]
    fn all_callback_that_is_another_tuple_is_an_error() {
        let expected = Err(NotAList);
        assert_eq_expected!(
            expected,
            all(&tuple(vec![atom("a"), atom("b")])).map(into_test_defs)
        );
    }

    #[test]
    fn all_callback_that_is_not_a_list_is_an_error() {
        let expected = Err(NotAList);
        assert_eq_expected!(expected, all(&atom("not_a_list")).map(into_test_defs));
    }

    #[test]
    fn groups_callback_that_is_not_a_list_is_an_error() {
        let expected = Err(NotAList);
        assert_eq_expected!(expected, groups(&atom("not_a_list")).map(into_group_defs));
    }
}
