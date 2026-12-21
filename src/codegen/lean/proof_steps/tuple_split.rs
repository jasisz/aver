//! A flat Aver tuple is a right-associated product in Lean. Eliminate each
//! product once, retaining the equation from the original subject to all
//! fields in their original order. Field types are inferred from the subject.

pub(super) fn render(
    on: &str,
    goal: &str,
    binders: &[String],
    hyp: &str,
    body: &str,
) -> Result<String, String> {
    if binders.len() < 2 {
        return Err("tuple split: a surface tuple has at least two fields".into());
    }
    // Motive and tail names must not capture any name in the rendered proof.
    let used = format!("{on} {goal} {hyp} {body} {}", binders.join(" "));
    let stem = (0..)
        .map(|i| format!("steps_tuple_{i}_"))
        .find(|stem| !used.contains(stem))
        .expect("an unused name");
    fn eliminate(
        on: &str,
        goal: &str,
        names: &[String],
        hyp: &str,
        body: &str,
        stem: &str,
        at: usize,
    ) -> String {
        let value = format!("{stem}value");
        let tail = format!("{stem}tail{at}");
        let subject = if at == 0 { on } else { &tail };
        let tuple = names[..at]
            .iter()
            .rev()
            .fold(value.clone(), |rest, name| format!("({name}, {rest})"));
        let branch = if at + 2 == names.len() {
            format!("fun {} {} {hyp} => {body}", names[at], names[at + 1])
        } else {
            let next_tail = format!("{stem}tail{}", at + 1);
            format!(
                "fun {} {next_tail} => {}",
                names[at],
                eliminate(on, goal, names, hyp, body, stem, at + 1)
            )
        };
        format!(
            "(Prod.casesOn (motive := fun {value} => ({on}) = {tuple} → {goal}) ({subject}) ({branch}))"
        )
    }
    Ok(format!(
        "({} rfl)",
        eliminate(on, goal, binders, hyp, body, &stem, 0)
    ))
}
