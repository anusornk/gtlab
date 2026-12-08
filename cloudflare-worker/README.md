# GTLab results-paragraph service (Cloudflare Workers AI)

The Worker turns the summary numbers of a GTLab analysis into an APA 7 results paragraph with a Workers AI model.
The model is reached through the AI binding, so no Cloudflare API token is needed. GTLab sends only the
"facts" (variance components, coefficients, intervals, cautions), never the scores.

## Deploy (once, about five minutes)
1. Install Node.js, then in this folder run `npx wrangler login` and sign in to the Cloudflare account that holds stoupsychometrics.com.
2. Choose a long random access key and store it as a secret: `npx wrangler secret put GTLAB_KEY`
3. `npx wrangler deploy`  — the service is then at `https://gtlab-ai.stoupsychometrics.com/interpret`
4. Check: open `https://gtlab-ai.stoupsychometrics.com/health` in a browser.

## Use from GTLab
In step 4 of the app, open "Reword with AI", choose "GTLab server (Cloudflare Workers AI)", and enter the access key
(or set the environment variables `GTLAB_AI_URL` and `GTLAB_AI_KEY` before starting GTLab).

## Protect your quota
The URL is public. The access key stops casual use, but a key shipped inside a public program is not secret.
Give the key only to your students or staff, change it with `wrangler secret put GTLAB_KEY` when needed, and add a
rate-limiting rule for `gtlab-ai.stoupsychometrics.com/interpret` in the Cloudflare dashboard (Security > WAF > Rate limiting rules),
for example 20 requests per minute per IP. Workers AI usage beyond the free daily allocation is billed to the account.

## Change the model
Edit `MODEL` in wrangler.toml (list models with `npx wrangler ai models list`) and deploy again.
