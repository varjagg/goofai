# goofai

A Common Lisp experiment in symbolic discovery. Give it observations. It invents
descriptions, looks for rules, generalizes over the rules themselves and proposes
specific observations that could change its mind. You can connect the loop to
an executable experiment. There are no weights, probabilities, language models
or remote services.

## OpenCyc and Simple Wikipedia

Run `./chat`. With the files below in `~/datasets/`, the default knowledge
base combines Wikipedia observations and the OpenCyc class hierarchy in
`.goofai/simplewiki.sqlite`. The first import takes several minutes. Subsequent
sessions reuse the database. Everything runs locally with SBCL, Quicklisp,
CL-PPCRE, CFFI, SQLite 3.35 or newer, `bzip2` and `gzip`.

- `simplewiki.xml.bz2` is the Simple English Wikipedia pages-articles dump.
- `opencyc-2012-05-10-readable.owl.gz` is the [OpenCyc readable OWL export](https://github.com/therohk/opencyc-kb).
  The export credits Cycorp, Inc. and credits Olena Medelyan and Catherine Legg
  for Wikipedia mappings under [CC BY 3.0](https://creativecommons.org/licenses/by/3.0/).

```text
> Is Terence Tao a researcher?
Yes. I infer that Terence Tao is a researcher.
> Why?
I followed this chain. Terence Tao is a mathematician. A mathematician is a scientist. A scientist is a researcher.
Simple Wikipedia, “Terence Tao” — Terence Chi-Shen Tao is a Chinese-Australian mathematician who currently resides in the United States
OpenCyc — Mathematician is a subclass of Scientist.
OpenCyc — Scientist is a subclass of Researcher.
```

Try “What does OpenCyc say about surgeons?” and “What does Simple Wikipedia
say about surgeons?” Compare “What kinds of doctors are there?” with “List
instances of doctors.” Ask “Are whales fish?” followed by “Why?” for an
example of an exclusion inferred from both sources.

To rebuild separately, choose a new database name and supply both local files.

```sh
./chat --index .goofai/new.sqlite ~/datasets/opencyc-2012-05-10-readable.owl.gz ~/datasets/simplewiki.xml.bz2
./chat .goofai/new.sqlite
```

The importer preserves the original OWL records and indexes names, comments
and resource links. Each resolved name points to one RDF identifier. Matching
uses class labels, aliases, canonical Wikipedia titles and the types reported
on a page. Ties can remain unresolved. Names can still be misinterpreted.
For instance, the medical and academic uses of “doctor” need different contexts.

The reasoning graph uses individual membership, subclass inheritance and
explicit disjointness. A class's own type describes that class. Its instances
inherit its superclasses. Negative answers require evidence, which may include
an exclusion between two ancestors. The reader targets the layout of this
specific OWL export. It preserves nested restrictions in XML without executing
them. The ontology has its own import transaction. If interrupted, rerun the
command to reuse the committed Wikipedia pages and restart the ontology step.

## Full English Wikipedia

Use an existing directory on a local drive with room for both the compressed
snapshot and the index. I would allow 100 GiB to start. This is a planning
estimate. The SQLite database size depends on the prose and extracted facts.
Run these commands from the project directory, substituting your own path.

```sh
./enwiki /Volumes/External/Wikipedia
./chat /Volumes/External/Wikipedia/enwiki.sqlite
```

The first command downloads [Wikimedia's English article snapshot](https://dumps.wikimedia.org/enwiki/latest/)
one compressed part at a time, verifies each against the [published checksums](https://dumps.wikimedia.org/enwiki/latest/enwiki-latest-sha1sums.txt)
and builds the index. It saves the dated list in `enwiki-shards.sha1` so the
same command can resume after interruption. It retains the downloaded files.
Use a fresh directory for a new snapshot. Only this download command needs
network access. The archive reader uses SBCL, Quicklisp, CL-PPCRE, CFFI,
SQLite 3.35 or newer and `bzip2`. Downloading also uses `curl` and `shasum`.

If you already have the article XML, skip the download. Supply either the
combined file or the individual article parts from one snapshot.

```sh
./chat --index /data/enwiki.sqlite /data/enwiki-latest-pages-articles-multistream.xml.bz2
./chat /data/enwiki.sqlite
```

For parts, pass `/data/enwiki-*-pages-articles-multistream*.xml-p*.bz2` as the
input instead. The importer reads compressed XML directly. Every 5,000 raw
pages it commits articles, edges and the resume position together. Repeating
the command skips completed parts and decompresses the interrupted part up
to its checkpoint. While the import runs, a second terminal can query
committed pages. Answers can change as articles and redirects arrive.

The English archive keeps cleaned introductions, body prose, redirects and
links from disambiguation pages. The prose reader generally skips templates,
tables, lists and reference sections. It extracts a subset of facts from sentences that
name the article subject. Try “What does Australia say about public broadcasters?”
to search a specific article for a literal phrase. “Tell me more” continues
from that passage. “Why?” gives the source of the previous answer.

The same workflow works with smaller local dumps. From Lisp, load the
optional system and close the database when finished.

```lisp
(asdf:load-asd (truename "goofai.asd"))
(ql:quickload "goofai/archive")
(goofai:index-archive "wiki.sqlite" #p"enwiki.xml.bz2" :limit 5000)
(let ((cat (goofai:open-archive "wiki.sqlite")))
  (unwind-protect (goofai:chat (goofai:make-dialogue :catalog cat))
    (goofai:close-catalog cat)))
```

The optional limit counts articles per input file. Repeat `index-archive`
without it to continue to the end.

## Talk to the system

Without the OWL export, a new Simple Wikipedia archive works on its own.
To query the committed portion during import, open
`./chat .goofai/simplewiki.sqlite` in another terminal.

For Simple Wikipedia dumps named `simplewiki*`, the archive stores the original
XML of every page in every namespace, including redirects, lists, categories,
templates and pages with no prose. The chat reports both the total page count
and the number with indexed prose. Only some sentences yield symbolic facts.
Chat also reads lists on demand. Try “What does 1924 say about Vladimir Lenin?”
To retrieve a page by exact title, including its namespace, use
`(goofai:page-xml cat "Doctor")` with an open archive.

Use `./chat path/to/dump.xml.bz2 2000` for a smaller slice or try
`./chat notes.txt`. The notebook and in-memory catalog need only CL-PPCRE
beyond ASDF. With no limit, other `simplewiki*` dumps use an archive under
`.goofai/` and `enwiki*` dumps use a sibling `.sqlite` file.

Here is a conversation using the local Simple English Wikipedia dump.

```text
> What is the capital of Norway?
Oslo is the capital of Norway.
> Is it in Europe?
Yes. I infer that Oslo is in Europe.
> How do you know?
I followed this chain. Oslo is the capital of Norway. Norway is in Europe.
Simple Wikipedia, “Oslo” — Oslo is the capital city of Norway
Simple Wikipedia, “Norway” — The capital is the city of Oslo
Simple Wikipedia, “Norway” — Norway is a country in the north of Europe
> Fido is a dog.
I recorded your statement. Fido is a dog.
> Is it a mammal?
Yes. I infer that Fido is a mammal.
```

Other useful questions include

- “Tell me about Alan Turing.” Follow with “Tell me more.”
- “What colour is the sky?” “Is grass green?” “What color are apples?”
- “Is gold yellow?” Follow with “Why?” or “What colour is it?”
- “What do penguins eat?” “Can they fly?” “Why?”
- “Which countries are in Europe?” “Name some planets.”
- “What do cats and dogs have in common?”
- “What concepts have you learned?” “What concepts apply to Oslo?”
- “What rules have you learned about cities?”

Ask “What features does gold have?”, “How does honey taste?” or
“What is the climate of Austria?” Follow with “Why?” for the source.
“How did you discover taste?” explains how the system identified the
property itself.

Enter one turn per line. Type `help` for examples or `quit` to exit.
Statements you teach it live in the current conversation. Both source indexes
persist between runs. To start a conversation from a Lisp REPL, load the
system as below, then use

```lisp
(defparameter *catalog* (open-catalog))
(ontology-count *catalog*)
(defparameter *dialog* (make-dialogue :catalog *catalog*))
(ask *dialog* "Tell me about Norway.")
(ask *dialog* "What is its capital?")
(chat *dialog*)
(close-catalog *catalog*)
```

`(chat *w*)` also works with any world you have populated yourself.
Use `(ask *w* "...")` for a single turn. A dialogue retains the subject
and evidence across turns, so pronouns and “Why?” can refer to a previous answer.

## Learning a new property

Start with an empty notebook using `./chat /dev/null`. Try these lines one at a time.

```text
Flecked is a finish.
Glossy is a finish.
Nara is flecked.
Dora is glossy.
How did you discover finish?
What values of finish do you know?
Nara is a glim.
Bela is a glim.
Bela is flecked.
Ciro is a glim.
What finish is Ciro?
Why?
Dora is a glim.
What finish is Ciro?
```

Two definitions paired with descriptions of different subjects identify
`finish` as a property. The reader revisits earlier descriptions and records
`("finish" "nara" "flecked")`. You can also name a property directly
with “Nara's finish is flecked” or define a scale with “Temperature is how
hot or cold something is.”

The first question about Ciro triggers a search for comparable cases.
Nara and Bela support the conjecture that Ciro is flecked. Once Dora
joins the same class, the observed finishes disagree and the system
withdraws that conjecture. Explicit negative evidence can also block it.
The search skips groups larger than 24 and requires two distinct witnesses.
For a feature conjecture, every other known member of the group must
have a recorded value and those values must agree. An unanswered case
leaves the question open. Chat prefers specific descriptions over a
conjecture. Try “What does chocolate taste like?” and then “Why?” to
see how it keeps descriptions of different varieties separate.
A conjecture never becomes a premise for another guess.

With an archive, the same question forms use property ranges and
subclasses from OpenCyc, definitions, examples, and recurring phrases
from Wikipedia. “Has a sweet taste” and “has a bitter taste” suggest a
slot that the article on taste can corroborate. The reader also examines
the subject's prose and linked infobox when asked. It can quote a condition
or describe a part, such as a tiger's fur. These readings are heuristic.
Some names have several senses and the reader can miss a qualification.

The vocabulary is built in memory on demand. Existing archives need no
reindexing. Use `(feature-names *dialog*)` and `(feature-values *dialog* "taste")`
to inspect it. Both functions also accept a notebook world.

## How a question drives discovery

```text
> Are Norwegians humans?
Yes. I infer that Norwegians are humans.
> Why?
I followed this chain. “Norwegians” is a demonym for Norway. A demonym denotes people. A person is a human.
Simple Wikipedia, “Norway” lists “Norwegians” as a demonym.
Simple Wikipedia, “Demonym” — A demonym or gentilic is a word used for people or the inhabitants of a place
OpenCyc — Person is a subclass of HomoSapiens.
> Are they mammals?
Yes. I infer that Norwegians are mammals.
> Are doctors human?
Yes. OpenCyc implies that doctors are humans.
> Are doctors physicians?
Yes, in OpenCyc’s terminology. Doctors are physicians. “Doctor” can also refer to a person with a doctorate.
> Are physicians doctors?
Yes, in OpenCyc’s terminology. Physicians are doctors.
```

A yes/no question first looks for direct evidence of either sign. If that
fails, the search follows definitions, roles and locations up to twelve levels
deep. A redirect can suggest a synonym when two number forms agree and the
source lacks its own article or role. This keeps the redirect from
“Norwegians” to “Norway” from turning the people into a country.

OpenCyc uses both “doctor” and “physician” for `Doctor_Medical`. It places
`Doctor_MD` under that class. Simple Wikipedia supplies the academic usage
from “Doctor (title)”. When two names point to the same OpenCyc class, chat
qualifies the answer and can show the shared identifier on request with “Why?”
For an ambiguous Wikipedia name, the system can also look for a single more
specific term on its disambiguation page. At least two subjects must have
both labels to support that reading.

When a link is missing, the system looks for rules that could answer the
question. It takes properties of the subject, follows them backwards through
the index to find peers, and checks their observations for counterexamples.
For example, ask “Is Makemake (dwarf planet) in the Solar System?” and then
“Why?” On the local dump, Eris and Haumea supply two independent examples
for a conjecture about the location of dwarf planets.

The question can also trigger induction of a missing class. Try these lines in
`./chat` with the full dump.

```text
Pim has blue whiskers.
Pim is a mammal.
Fiv has blue whiskers.
Fiv is a mammal.
Tovi has blue whiskers.
Does Tovi have hair?
Why?
Tovi is not a mammal.
Does Tovi have hair?
```

The question about hair leads back to the mammal article. The two examples
suggest that Tovi might be a mammal. The last statement blocks that guess,
so the answer changes to “I don't know.” Neither inferences nor conjectures
become observations. Two examples can support a bad rule, and search limits
can hide relevant evidence. The English reader can also misinterpret a name,
tense or definition. Ask “Why?” to inspect the premises and sources.

Asking for concepts or patterns runs discovery on the conversation's graph.
It includes the relevant facts recalled from both indexes during the dialogue.

## Run the discovery demos

With SBCL, Quicklisp in `~/quicklisp` and CL-PPCRE installed, run from this directory.

```sh
sbcl --script run.lisp
sbcl --script run.lisp --lab
sbcl --script run.lisp my-notes.txt
sbcl --script run.lisp simplewiki-latest-pages-articles.xml.bz2 2000
```

The default corpus is a small, deliberately incomplete set of original
observations in [notes.txt](notes.txt). The first command shows open questions
and explains one analogy. The lab studies transformations of strings. Use
`XDG_CACHE_HOME=/tmp/goofai-cache` before the command if ASDF's usual cache is
read-only.

## Follow a discovery

```lisp
(asdf:load-asd (truename "goofai.asd"))
(ql:quickload :goofai)
(in-package :goofai)

(defparameter *w* (make-world))
(read-corpus *w* "notes.txt")
(discover *w*)
(report *w*)
(why *w* '("in" "lima" "south america"))
(why *w* '("denser than" "gold" "copper"))
(schemata *w*)
```

The learner reconstructs a capital's location from the country it belongs to.
Separately it finds two instances of transitivity in size comparisons and two
in temperature comparisons. Abstracting the shared predicate gives a rule
about rules. Just one complete density comparison chain is then enough to
suggest applying the same pattern to gold, lead and copper. Inspect the
`:origin` and `:precedents` in `why`. This transfer is conjectural.

Try changing the evidence.

```lisp
(defparameter *flight* '("can" "robin" "fly"))
(questions *w* *flight*)
(why *w* *flight*)
(read-text *w* "A penguin is a bird. It has a keel. It has wings. It cannot fly.")
(discover *w*)
(why *w* *flight*)
(gaps *w* *flight*)
```

An ostrich already rules out “birds can fly.” Two candidate repairs use a keel
or asymmetric flight feathers. The robin is a useful question because only one
of these conditions is recorded for it. The penguin defeats the keel explanation.
The robin's flight is now unknown. Working backwards, `gaps` finds a concrete
premise to investigate, whether the robin has asymmetric flight feathers.
No observation about the robin was added in the process.

## The model

- Triples are `(relation subject object)` of strings. Keywords are variables.
  `!` prefixes an explicit negative relation. `status` returns `:yes`, `:no`,
  `:both` or `:unknown`. Conflicting observations are retained and excluded
  from use as premises. For a declared function, a different
  observed output refutes a prediction. Use `(make-world :functions '("reverse"))`.
- `tell` takes a world, a triple and an optional source. `forget` withdraws a
  triple. Changing the observations clears the learned theory. `discover`
  rebuilds it. `facts` and `solve` always query the observation graph.
- A rule's `clause` lists the conclusion first, followed by conjunctive premises.
  The search reconstructs edges along paths in either direction. It tries both
  fixed objects and variable endpoints. Variables in learned rules denote
  distinct entities, separate from constants. Ordinary induction needs two
  examples with disjoint variable bindings. Symmetric paths cannot assign
  directional roles.
- `refutations` retains failed rules and their counterexamples. The learner
  searches for inclusion-minimal sets of extra premises that preserve the
  positive examples and exclude every observed counterexample. Missing evidence
  can make a condition appear useful. In `deferred`, a proposed constant
  competes with a value never seen alongside it in a successful case.
- `concepts` are executable descriptions made from properties shared by
  example subjects. `questions` prioritizes opposite predictions and cases
  where rival repairs apply differently. `why` shows supporting observations
  and the earliest derivations. `gaps` finds single missing ground premises.
- `investigate` takes a world and a function of one signed triple. Return
  `:yes`, `:no` or `:unknown` and an optional source as a second value.
  It asks its own questions and rebuilds after each answer that supplies
  evidence. It returns the history, including the rule behind each probe.

```lisp
(facts *w* '(:relation "lima" :object))
(solve *w* '("capital of" :city :country) '("in" :country "europe"))
(loop for c in (concepts *w*) collect (list c (members *w* c)))
(questions *w* '("denser than" :a :b))
```

## Local text and Simple Wikipedia

`read-text` returns extracted triples and skipped sentences. `read-corpus`
reads UTF-8, one paragraph per line. The shallow English grammar recognizes
definitions, roles, comparisons, some negations, verbs and local pronouns.
It can misread names, qualifiers, tense, plural forms and pronoun references.
A sentence is evidence of what the reader extracted. Inspect the source with
`why` and correct mistakes with `forget` and `tell`.

```lisp
(defparameter *wiki* (make-world))
(read-wiki *wiki* #p"simplewiki-latest-pages-articles.xml.bz2" :limit 2000)
(discover *wiki* :subject "london")
(report *wiki*)
```

`map-wiki` streams nonempty main-space article leads from a local pages-articles
XML file or character stream. Compressed paths use local `bzip2`. It strips
common markup and retains definitions following a redirect directive.
The optional `:metadata` callback receives (field title value). No dump is bundled.
The noninteractive CLI defaults to 1,000 leads and accepts a subject after
the page count. Unlike the indexed chat, this mode builds the entire graph
for that slice in RAM. Start with a small slice. To curate a slice, use
`map-wiki` with a function of title and lead that calls `read-text` selectively.

`discover` defaults to paths of length 2 (`:depth` accepts 1–5), at most two
added conditions (`:guards`), and one prediction round. `:width 32` skips
expansion from high-degree vertices during proposal generation. Use `:width nil`
to lift that bound. `:constants nil` disables fixed-object proposals.
`:subject` restricts prediction to one subject in every round. Larger `:rounds`
allow chained guesses in a separate graph. They can amplify errors. Discovery
always starts from observations alone. Dense joins can be expensive.

## Executable discovery

```lisp
(multiple-value-bind (world log) (word-lab :budget 20)
  (values (laws world) log))

(multiple-value-bind (equations world programs)
    (synthesize (word-operations) '("cedar" "apple" "peach" "sand") :depth 5)
  (values (rewrite '("reverse" "tail" "reverse") equations)
          world (length programs)))
```

`explore` accepts an alist of names and pure unary string functions plus
starting strings. After initial observations it uses the same inquiry loop
as the text learner. `word-lab` supplies six functions. Its rules can be wrong.

`synthesize` requires total functions. It closes the starting set under all
operations, then builds programs breadth first. Programs with equal outputs
on **every** reachable input share a shortest representative. Reductions are
valid throughout that finite domain, including inside a longer pipeline.
Programs execute left to right. The empty program is the identity. The example
reduces to `("init")`. The domain limit defaults to 10,000 elements. Exceeding
it signals an error. Increasing the program depth can require substantial memory.
