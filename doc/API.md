# Public API of the Belenios web server

Logged in administrators can get an "administrator" API token at
`/api-token`. This token expires when the administrator logs out, or
after 24 hours (or when the server is restarted).

For each draft, a token is generated for the credential authority. It
is embedded in the link sent by the administrator to the credential
authority.

The token (of the administrator or of the credential authority) must
be given in an HTTP header:

    Authorization: Bearer $API_TOKEN

For `send-message/*` endpoints, the header should be:

    Authorization: Belenios-HMAC $HMAC

An HTTP error 401 (Unauthorized) is returned when the header is
invalid.

The root of the API is at `/api/`. All endpoints below are relative to
this root.

`PUT`, `POST` and `DELETE` requests support the `If-Match` header: if
present, it must be the SHA256-Base64Compact of what would be returned
by a `GET` request (if supported) on the same endpoint. This is
typically used to avoid silent conflicts. An HTTP error 412
(Precondition Failed) is returned when there is no match.

Drafts and trustees are owned by a list of administrator accounts,
given (as account ids) when they are created, and editable for
drafts. The administrator making the request must be part of the
list, but the other ids are not checked: they may refer to accounts
that do not exist, or whose owners did not consent. Choosing the
owners is the responsibility of the administrator; the listed accounts
gain rights on the draft or trustees, but no obligation.

# Endpoints

Here, we give for each endpoint the available methods and their
types. They refer to types defined in `src/common/api/serializable.atd`.

## `configuration` (anybody)

### `GET`: unit -> configuration

## `readonly`

### `GET`: unit -> bool (anybody)
### `PUT`: bool -> unit (server admin)

## `send-message/internal`

### `POST`: message_payload -> json

## `send-message/external`

### `POST`: message_payload -> json

## `send-message/default`

### `POST`: message_payload -> json

## `account` (administrator)

### `GET`: unit -> api_account
### `PUT`: api_account -> unit

## `login/admin/$SERVICE` (anybody)

Use this endpoint to get an API token suitable for the authenticated
administrator endpoints in a programmatic way. `$SERVICE` is the
`name` attribute of an authentication (`<auth>` element) declared in
the configuration file. The details of endpoints and what they expect
depend on the authentication method.

A token is valid for 24 hours, or until `DELETE` (below) is called.

## `login/admin` (administrator)

### `DELETE`: unit -> unit

## `login/voter` (voter)

Use this endpoint, with the state returned by
`elections/$UUID/ballots` as bearer token, to authenticate a voter. As
for `login/admin/$SERVICE`, the details depend on the authentication
method.

## `elections` (administrator)

### `GET`: unit -> summary_list
### `POST`: draft -> uuid

## `elections/$UUID/draft`

### `GET`: unit -> draft (anybody)
### `PUT`: draft -> unit (administrator)
### `POST`: draft_request -> unit (administrator)

## `elections/$UUID/draft/voters`

### `GET`: unit -> voters (administrator or credential authority)
### `PUT`: voters -> unit (administrator)
### `POST`: voters_request -> unit (administrator)

## `elections/$UUID/draft/credentials/token` (administrator)

### `GET`: unit -> string

## `elections/$UUID/draft/credentials/public`

### `GET`: unit -> public_credentials (anybody)
### `POST`: public_credentials -> unit (credential authority)

## `elections/$UUID/draft/credentials/private` (administrator)

### `GET`: unit -> private_credentials

## `elections/$UUID/draft/status` (administrator)

### `GET`: unit -> draft_status

## `elections/$UUID`

### `GET`: unit -> election_status (anybody)
### `POST`: admin_request -> unit (administrator)
### `DELETE`: unit -> unit (administrator)

## `elections/$UUID/audit-cache` (anybody)

### `GET`: unit -> audit_cache

## `elections/$UUID/sealing-log` (administrator)

### `GET`: unit -> json-stream

## `elections/$UUID/election` (anybody)

### `GET`: unit -> json

## `elections/$UUID/logo`

### `GET`: unit -> image/png (anybody)
### `PUT`: image/png -> unit (administrator)

## `elections/$UUID/trustees` (anybody)

### `GET`: unit -> 'a trustees

## `elections/$UUID/automatic-dates`

### `GET`: unit -> election_auto_dates
### `PUT`: election_auto_dates -> unit (administrator)

## `elections/$UUID/voters` (administrator)

### `GET`: unit -> voters

## `elections/$UUID/records` (administrator)

### `GET`: unit -> records

## `elections/$UUID/trustee` (trustee)

### `GET`: unit -> election_trustee_status
### `POST`: json -> unit

Depending on the state of the election, the posted JSON is an
acknowledgement (while the election is open or closed, at most once
per trustee), a shuffle (while shuffling) or a partial decryption
(once the encrypted tally has been computed).

## `elections/$UUID/nh-ciphertexts` (anybody)

### `GET`: unit -> 'a nh_ciphertexts

## `elections/$UUID/encrypted-tally` (anybody)

### `GET`: unit -> 'a encrypted_tally

## `elections/$UUID/shuffles` (administrator)

### `GET`: unit -> shuffles

## `elections/$UUID/shuffles/$ADDRESS` (administrator)

### `POST`: shuffler_request -> unit

## `elections/$UUID/partial-decryptions`

### `GET`: unit -> partial_decryptions (administrator)

## `elections/$UUID/objects/$HASH` (anybody)

### `GET`: unit -> json

## `elections/$UUID/archive-header` (anybody)

### `GET`: unit -> archive_header

## `elections/$UUID/last-event` (anybody)

### `GET`: unit -> last_event

## `elections/$UUID/roots` (anybody)

### `GET`: unit -> roots

## `elections/$UUID/ballots`

### `GET`: unit -> ballots_info (anybody)

### `POST`: ballot -> json (anybody)

## `elections/$UUID/ballots/$PREFIX`

### `GET`: unit -> ballot_dynamic_records (anybody)

## `elections/$UUID/archive.zip`

### `GET`: unit -> archive.zip (administrator)

## `trustees` (administrator)

### `POST`: trustees_root_request -> uuid

## `trustees/$UUID`

### `GET`: unit -> trustees_status (anybody or administrator)
### `POST`: trustees_uuid_request -> unit (administrator)

## `trustees/$UUID/$TOKEN/trustee`

### `GET`: unit -> trustees_trustee_status
### `POST`: json -> unit

## `trustees/$UUID/$TOKEN/pedersen-events`

### `GET`: unit -> text/event-stream

## `cast-result/$STATE`

### `GET`: unit -> cast_result

## `credentials/belenios`

### `POST`: credentials_response -> unit

## `credentials/server`

### `POST`: credentials_request -> unit

## `credentials/server/credits/$UUID`

### `GET`: unit -> credentials_credits (credential operator)
