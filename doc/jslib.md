# JavaScript API for voting booths

`belenios_jslib.js` is a library that implements the operations needed
by a voting booth (checking a credential, encrypting a ballot...) in a
browser, without any user interface. It is compiled from OCaml, from
`src/web/clients/jslib/belenios_jslib.ml`.

A Belenios server distributes it as `static/belenios_jslib.js`.

## Loading

    <script src="static/belenios_jslib.js"></script>

This defines a global object, `belenios`, with the methods described
below.

The library loads `libsodium.wasm` from the directory it has been loaded
from. If this fails, a slower implementation is used for computations
with the Ed25519 group.

## Typical usage

    await belenios.init({ root: "" });
    const engine = belenios.createEngine();
    engine.setElection(rawElection);
    await engine.setCredential(credential);
    const choices = [[1, 0], [0, 0, 1]];
    const { ballot, tracker } = await engine.encryptBallot(choices);

where `rawElection` is the contents of `api/elections/$UUID/election`, as
a string (see [API.md](API.md)).

Then, the booth can either submit `ballot` itself, or call
`engine.submitBallot()`.

## Errors

Long operations return a promise. When it is rejected, or when
`setElection` throws an exception, it is with an instance of `Error`. Its
`message` describes the problem, and its `code` is set in the following
cases:

 - `"INVALID_CREDENTIAL"`, by `setCredential`;
 - `"BALLOT_REJECTED"`, by `submitBallot`.

## Methods of `belenios`

### `init({root})`

Must be called first. It sets the `lang` and `dir` attributes of the
document, and loads the translations of the messages of the library.
`root` is the URL of the root of the Belenios server, relative to the page,
and is either empty or ends with `/`.

Returns a promise that is fulfilled when the library is ready.

### `createEngine()`

Returns a new object, called `engine` below, that keeps the state of a
vote: an election, a credential and an encrypted ballot.

### `getLanguage()`

Returns the code of the language of the user, e.g. `"en"`. It is the one
chosen on the Belenios server, or else the one of the browser.

### `markup(functions, text)`

Renders the name of a question or of an answer, which may contain some
formatting. `functions` is an object with the following methods, which
return values of any type (strings, React elements...):

 - `text(key, string)`;
 - `bold(key, children)` and `italic(key, children)`, where `children`
   is an array of values returned by these methods;
 - `link(key, target, label)`, where `target` and `label` are strings;
 - `result(children)`, called in the end with all values;
 - `error(text)`, called instead of `result` when `text` is invalid.

`key` is the index of the item in its parent. The returned value is the
one of `result` or `error`. These methods are given untrusted contents,
and must escape them if they build HTML.

### `setLogo(uuid)`

Shows the logo of the election, if there is one, in the element whose id
is `election_logo`.

## Methods of `engine`

The ballot depends on the credential, which depends on the election.
Setting one of them first forgets the ones that depend on it, even if it
fails. If this happens while a promise returned by `setCredential` or
`encryptBallot` is pending, this promise is rejected.

### `setElection(rawElection)`

Sets the election. `rawElection` is a string. It must be exactly what the
server sends, because the fingerprint of the election, which is included
in ballots, depends on it.

### `getFingerprint()`

Returns the fingerprint of the election, or `undefined` if there is none.

### `setCredential(credential)`

Sets the private credential entered by the voter. `setElection` must have
been called before. Returns a promise, which is rejected with the code
`"INVALID_CREDENTIAL"` if `credential` is not a credential.

Only the format of the credential is checked. A credential that does not
belong to the election is only rejected by the server, when the ballot is
submitted.

### `encryptBallot(choices)`

Creates a ballot. `setCredential` must have succeeded before. `choices` is
an array with the answer to each question (see below).

Returns a promise of an object with two strings:

 - `ballot`, the encrypted ballot, ready to be submitted;
 - `tracker`, its smart ballot tracker.

The promise is rejected, for example, when there is a wrong number of
answers.

This computation can be long, and blocks the page.

### `getEncryptedBallot()`

Returns the last result of `encryptBallot`, or `undefined` if there is
none.

### `getTrackerAsDownload()`

Returns an object with two strings, meant for the attributes of a link
that lets the voter save their smart ballot tracker:

 - `filename`, for the `download` attribute;
 - `contents`, for the `href` attribute (it is a `data:` URL).

Returns `undefined` if there is no encrypted ballot.

### `submitBallot()`

Submits the encrypted ballot to the server, and returns a promise.

If the server accepts the ballot, the promise is fulfilled, and the user
is being redirected to the authentication page. After that, the user comes
back to the booth of the server (`vote`), with a `state` parameter in the
fragment of the URL.

If the server rejects the ballot, the promise is rejected with the code
`"BALLOT_REJECTED"`, and a `message` that is the reason, in the language of
the user. It is meant to follow "Your ballot is rejected, because". There
is no redirection. Other errors have no `code`.

### `renderConfirmation(container, state)`

Replaces the contents of the DOM element `container` with the result of
the submission. Returns a promise that is fulfilled when this is done.

`state` is the parameter mentioned above. It must be omitted when the
server has rejected the ballot in `submitBallot`: the reason is then shown.

## Format of choices

The answer to each question depends on its type.

 - `"Homomorphic"`: an array with 1 for each selected answer, and 0 for
   the others. If blank vote is allowed (`blank` is `true`), there is an
   additional item at the beginning: it is 1 for a blank vote (and all
   others are 0), and 0 otherwise.
 - `"NonHomomorphic"`: an array with a number for each answer. It depends
   on `extra.method`:
     - `"MajorityJudgment"`: the grade, from 1 (the first one) to the
       number of grades;
     - `"Schulze"`: the rank, starting from 1 (the preferred one). Several
       answers can have the same rank. 0 means "not ranked";
     - `"STV"`: the rank, starting from 1 (the preferred one). Two answers
       cannot have the same rank, and no rank can be skipped. 0 means "not
       ranked".

   In all these methods, a blank vote is represented by zeros.
 - `"Lists"`: an array with, for each list, an array with one item for the
   list itself, followed by one item for each candidate. They are 1 if the
   list or candidate is selected, and 0 otherwise. Exactly one list must
   be selected, with at least one of its candidates. All items of the
   other lists must be 0.

`encryptBallot` rejects most invalid choices, but not all of them, so the
booth must check them first:

 - with non-homomorphic questions, the meaning of numbers is not checked.
   The server accepts the ballot, but it is counted as invalid if, for
   example, a grade is missing or two answers have the same rank in STV;
 - if several lists are selected, a ballot is created, but it is invalid
   and the server rejects it.

For example, with a homomorphic question with a blank vote and two
answers, a majority judgment question with three answers, and a question
with two lists of two candidates:

    [[0, 1, 0], [2, 1, 3], [[0, 0, 0], [1, 1, 0]]]

## Tests

`tests/jslib/check.sh`, which is run by `make check`, uses the library in
Node.js to create a ballot, and checks it with `belenios-tool`. Only
`createEngine`, `setElection`, `getFingerprint`, `setCredential` and
`encryptBallot` are tested there.
