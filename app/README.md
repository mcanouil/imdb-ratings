# Ticket scanner

Mobile web app that scans a cinema ticket, resolves the film to an IMDb id, and commits a new row to `data/theatres.csv`.

## Develop

```bash
cd app
npm install
npm run dev        # local dev server
npm test           # unit tests (parse / IMDb query / CSV insert)
npm run build      # type-check + production build to dist/
```

## How it works

- **OCR**: Tesseract.js (`fra`) reads the ticket photo client-side (`src/ocr.ts`).
- **Parse**: `src/parseTicket.ts` extracts theatre / room / date / time / title; every field is editable before submit.
- **IMDb**: `src/imdb.ts` asks the gateway route `/imdb/suggest`, which fetches the title suggestions from IMDb as JSON.
- **Auth**: GitHub App device flow via the Netlify gateway at `api.canouil.dev` (`src/auth.ts`). The gateway keeps the GitHub token and sets a session cookie; the app stores no credential.
- **Commit**: `src/github.ts` sends the row to the gateway, which inserts it in descending `date_time` order and commits it to `main`. This triggers the existing `render.yml`.

## Configuration

Endpoints and repo target live in `src/config.ts`.

The one-time manual setup (GitHub App, Netlify gateway + OVH CNAME, Pages) is documented in
`.claude/dev-plans/design-a-movie-web-cheeky-sundae.md`.
