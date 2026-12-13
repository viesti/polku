# Monster Boss example

A blank frontend-only app to build through Polku. There is no backend: shadow-cljs's built-in dev server serves the page.

## Run it

Requirements: Node 20+, a JDK and Chrome. From this directory:

```sh
npm install          # also builds packages/polku, which the app links
npm run dev          # shadow-cljs (with its dev server), Tailwind, polku server
```

The app opens at http://localhost:3200.

## Ports

Monster Boss uses its own ports so it can run next to [Mine Valley](../terraria-clone) (3000, 9630, 4777) and [Roboland](../roboland) (3100, 9730, 4877):

| Port | What |
| --- | --- |
| 3200 | the app (shadow-cljs `:dev-http`) |
| 9830 | shadow-cljs server: live reload websocket and the shadow-cljs UI |
| 9831 | shadow-cljs nREPL |
| 4977 | Polku ingest server |

All of them listen on localhost only.

## Run it next to other examples

Polku's widget saves by committing every change in the repository and can switch the checkout to another branch from its History panel. Two examples driven from the same checkout would commit and switch each other's files, so run Monster Boss from a clone of its own:

```sh
git clone <this repository> ~/projects/polku-monster-boss
cd ~/projects/polku-monster-boss/examples/monster-boss
npm install
npm run dev
```

Start its agent in the same directory with `npm run agent` (Claude Code) or `npm run agent:agy` (Antigravity CLI). Each checkout has its own `.polku` workspace, git index and branch.

## Behind a reverse proxy on one HTTPS name

When the proxy forwards `/polku/*` to port 4977 and `/shadow/*` to port 9830 (removing the prefix), and everything else to port 3200, start with

```sh
POLKU_ENDPOINT=/polku SHADOW_DEVTOOLS_URL=https://<host>/shadow POLKU_ORIGIN=https://<host> npm run dev
```

With Caddy:

```caddy
@monster-boss host monster-boss.<domain>
handle @monster-boss {
	handle_path /polku/* {
		reverse_proxy localhost:4977
	}
	handle_path /shadow/* {
		reverse_proxy localhost:9830
	}
	handle {
		reverse_proxy localhost:3200
	}
}
```

`POLKU_ENDPOINT` sets the address the widget sends to, and bin/shadow-watch passes `SHADOW_DEVTOOLS_URL` to shadow-cljs as the live reload address. Without `POLKU_ORIGIN`, the Polku server answers the widget's requests with 403. All three are read when `npm run dev` starts, so restart it to change them.

## Keep changing it

Start the agent in a second terminal — `npm run agent` for Claude Code, or `npm run agent:agy` for Antigravity CLI — press Record in the page and describe the next change. The [demo README](../../demo/README.md) explains recording and agent options in more detail.

To discard your changes and return to the committed version, stop `npm run dev` and the agent, then run `bb reset` (needs [Babashka](https://babashka.org)).
