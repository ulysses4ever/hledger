# hledger-web browser tests

End-to-end tests for the hledger-web UI, using [Playwright](https://playwright.dev).
Unlike the yesod-test suite (`Hledger/Web/Test.hs`), these run a real browser, so
they cover the parts of hledger-web that only exist once javascript runs: the add
form, autocomplete, the date picker, keyboard shortcuts, sidebar state, and hash
highlighting.

- `webui.spec.js` — the UI's current behavior, so that changes to it are deliberate.
- `security.spec.js` — journal data is rendered as text and not markup, including the
  data handed to the autocomplete's javascript. `fixture.journal` deliberately
  contains html/javascript payloads for this. Also the Content-Security-Policy: it is
  sent, nothing on any page violates it, and a script without the nonce is blocked.
- `color-scheme.spec.js` — the dark color scheme: no page or dialog is left light or
  hard to read in it, and the register chart is drawn again when the scheme changes, and
  for printing.
- `phone.spec.js` — the pages at a phone's width (#340): none is wider than the
  screen or scrolls sideways inside, every amount is in view, the journal (showing both
  sides) stacks its rows and the register shows each as a block, account names wrap
  rather than being cut off, and the add form's fields have room for what they hold.
  (`color-scheme.spec.js` checks the dark scheme at a phone's width too.)
- `account-page.spec.js` — an account's register as phone money apps show an account: its
  balance, the period's previous balance and what was paid in and spent, and on a phone the
  rows under a heading per day with its total, each with the balance after it.
- `account-names.spec.js` — the journal and register show account names without their
  top level, with › between the parts, and keep the full name as the title and the text.
- `phone-journal.spec.js` — on a phone, the single-sided journal shows each entry as one
  block, as a phone money app does: what it was for and how much, colored by whether it
  was spent or earned; its date and the account paid from or into; its payee and note.
- `tabbar.spec.js` — on a phone, the tab bar along the foot of the screen: its tabs'
  names and links, the one for the page shown marked, the + opening the add dialog, Search
  opening the search form (without javascript too), the page never covered, and no bar on
  a wide screen.
- `single-sided.spec.js` — the journal shows each entry single-sided, and both sides when
  the box above it is ticked, a choice kept across pages, and without javascript too.
- `custom-css.spec.js` — `--css`, an instance's own stylesheet: it applies within the
  Content-Security-Policy, can rearrange the journal page's parts, and can give the
  entries icons by the account their rows name. This spec starts a second hledger-web,
  with `--css`.
- `receipt.spec.js` — `--receipt-reader`, filling the add form from a receipt's photo:
  what is filled and what is kept, on a second scan too, the photo made small enough to
  send, a PDF sent as it is, what the form says when the receipt was not read, and having a photo that was
  read quickly read again. This spec starts a second
  hledger-web, with a script that stands in for the reader.
- `month-view.spec.js` — the journal and an account's register open on today's month
  (here `--today`), with links to the months before and after, and the journal says how
  much the month spent and earned. This spec starts a second hledger-web, without the
  `--all-time` the others use.
- `paging.spec.js` — the journal and register views page their transactions (#586):
  what only a browser shows, a paged page loading without policy violations or
  errors, the register chart drawn from the page's rows, and a link to a
  transaction on another page scrolling to it. This spec starts a second
  hledger-web on a generated journal of 2300 transactions.
- `helpers.js`, `server.js` — shared by the specs: collecting policy violations and page
  errors, and starting hledger-web.
- `browse-mode.spec.js` — the default mode (no `--serve`), where each page pings
  the server while it is open so that it keeps serving, and says so when it can't
  reach the server. This spec starts a second hledger-web, with `--port 0` and the
  browser launcher stubbed, and checks that the browser is opened at the port the
  OS chose; it is skipped on Windows, where the launch cannot be intercepted.

Nothing here is part of `stack build` or `stack test`; the suite is opt-in and needs
node only to run it.

Each run starts its own hledger-web on port 5099 (override with `HLEDGER_WEB_PORT`)
against a scratch copy of `fixture.journal`, and stops it afterwards. The tests add
and edit transactions, so they need `--allow=edit`, which the setup passes, with
`--all-time`, so that the journal and registers show all of the fixture's dates.

## Setup (once)

Note: running these tests means installing and running javascript tooling from
the npm registry, and a browser it downloads. That is more exposure than the
rest of hledger's test suites carry, and the npm ecosystem has a history of
compromised packages. The settings below reduce the risk but do not remove it;
if that is not a trade you want to make on a machine you care about, run these
tests in a container or a throwaway environment, or not at all. The Haskell
suites (`stack test`) need none of this.

Uses [pnpm](https://pnpm.io) (>= 10). Config is in `pnpm-workspace.yaml`:
- `onlyBuiltDependencies: []` (no dependency build scripts run) and
- `minimumReleaseAge: 1440` (nothing published in the last 24h).
- `pnpm-lock.yaml` is committed. The one dependency is `@playwright/test`.

```sh
corepack enable                        # use the pnpm version pinned in package.json
cd hledger-web/test/browser
pnpm install --frozen-lockfile         # install exactly what pnpm-lock.yaml pins
pnpm exec playwright install chromium  # download the test browser
```

## Run

    # using a hledger-web binary on $PATH:
    pnpm test

    # or say how to run hledger-web (eg to test your working copy):
    HLEDGER_WEB="stack exec -- hledger-web" pnpm test

    # just the security tests:
    pnpm test security

    # watch the browser while it runs:
    pnpm test:headed

    # run one test:
    pnpm exec playwright test -g "adds a transaction"
