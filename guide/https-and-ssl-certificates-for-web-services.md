# HTTPS and SSL certificates for web services

Your web service app can serve HTTPS on a DNS name, an IPv4 address or an IPv6 address. Pine acquires and renews a separate TLS certificate for each address using ACME and [Certes](https://github.com/fszlin/certes).

Start the server with Docker or the CLI, then configure addresses and certificate authorities through the same authenticated admin API. Changes take effect without restarting the server, redeploying the app or changing Docker settings. The HTTPS store is separate from the app's database and deployment history.

This guide applies to builds containing managed HTTPS. Older images, including v0.7.1, do not include it.

## Prepare the server

1. Give the server a stable public address. For DNS names, point each A and AAAA record at a reachable server. Remove stale records, including stale IPv6 records. A public IP certificate needs no DNS record. Public issuers cannot validate private, loopback or documentation addresses.
2. Allow inbound TCP **80 and 443** in Ubuntu and in the provider firewall. Forward both ports to Pine. Allow outbound HTTPS to your issuers. Check that another process does not already own either port. Keep the system clock synchronized.
3. Keep admin port **4000** private. The certificates protect the app's public endpoint only. The admin API uses HTTP Basic authentication on a separate listener. Bind the admin listener or Docker port to loopback and use an SSH tunnel.
4. Keep the whole HTTPS store on durable storage. The server needs write access. One Pine instance owns a store at a time.

## Run the Docker image

Run this on the server. Choose a published tag containing this feature, or build the checked-out revision locally with `docker build -t pine-with-https ./implement` and set `PINE_IMAGE=pine-with-https` first.

```bash
read -rsp 'Pine admin password: ' APPSETTING_adminPassword
echo
export APPSETTING_adminPassword
docker volume create pine-app
docker volume create pine-https
docker run -d --name pine-app --restart unless-stopped \
  -p 80:80 -p 443:443 -p 127.0.0.1:4000:4000 \
  --mount source=pine-app,destination=/pine-vm/process-store \
  --mount source=pine-https,destination=/var/lib/pine/https \
  --env APPSETTING_adminPassword \
  "${PINE_IMAGE:-ghcr.io/pine-vm/pine}"
unset APPSETTING_adminPassword
```

The image sets `PINE_HTTPS_STORE=/var/lib/pine/https`. CLI options after the image name override this default. Protect access to the Docker daemon because anyone with access can inspect the password in the environment.

**When replacing a container**, stop the old container and reuse both named volumes. If you used an earlier image with a different HTTPS mount point, mount your existing HTTPS volume at `/var/lib/pine/https` in the new container. This keeps the account keys, certificates, renewal schedule and retry history together. Starting with an empty store and reconfiguring the same addresses can trigger new orders.

## Run the CLI

Use a dedicated service user. Give the executable permission to bind ports 80 and 443, for example with a systemd unit setting `AmbientCapabilities=CAP_NET_BIND_SERVICE`. Alternatively forward the public ports to unprivileged local ports. Use a private directory outside your app source and process history.

```bash
read -rsp 'Pine admin password: ' APPSETTING_adminPassword
echo
export APPSETTING_adminPassword
pine run-server --process-store /var/lib/pine/process-store \
  --admin-urls 'http://127.0.0.1:4000' \
  --https-store /var/lib/pine/https
```

The public defaults are `http://*` and `https://*` on ports 80 and 443. To bind other ports, pass for example `--public-urls 'http://*:8080,https://*:8443'`. HTTP-01 still requires external port 80. Automatic redirects use the configured HTTPS port, so use the standard ports if remapping would give clients the wrong URL. Both listeners must start before Pine will order certificates. An HTTP-only deployment can continue to use `--public-urls 'http://*:80'`.

| CLI option | Default | Contents |
|---|---|---|
| `--https-store` | `PINE_HTTPS_STORE` or `./pine-https` | Common parent |
| `--https-state` | `<parent>/state` | Addresses, authority settings, EAB secrets, retry history and writer lock |
| `--https-accounts` | `<parent>/accounts` | ACME account keys and registration history |
| `--https-certificates` | `<parent>/certificates` | Certificate chains, private keys and pending orders |
| `--https-logs` | `<parent>/logs` | Rotating JSON Lines files |
| `--https-log-files` | 128 | Maximum files retained. Zero keeps all files. |

Overrides are independent paths. For example, `--https-store /var/lib/pine/https --https-logs /var/log/pine/https` leaves keys and state under the common parent. Use absolute paths in service units. On Unix Pine creates private directories and owner-only files. Set permissions on existing directories yourself. The files contain unencrypted private keys. Keep them out of version control, public mounts, deployment archives and process-store APIs. Protect and back up all directories together. Restoring only the app history cannot restore certificates or issuer limits.

On Windows, the account running the server needs access to its default key store. Pine imports each server key into a temporary Windows key container for Schannel, the Windows TLS provider. The certificate and key in `--https-certificates` remain the source for subsequent starts.

## Enable HTTPS through the admin API

### Connect to the admin listener

Run this on your workstation and leave the SSH connection open.

```bash
ssh -N -L 4000:127.0.0.1:4000 user@your-server
```

In another terminal, inspect the current settings. Each `curl -u admin` command prompts for the admin password.

```bash
admin=http://127.0.0.1:4000
curl -u admin "$admin/api/https/configuration"
curl -u admin "$admin/api/domains"
```

The response lists the configured authorities and the available presets. On a fresh server, Let's Encrypt production is configured with `acceptTerms` set to `false`. No orders are placed until you accept the issuer's terms and configure an eligible address. If `unavailable` contains a message, check that both public listeners started.

### Test with Let's Encrypt staging

Use staging first to check public reachability without spending production orders. Review the [issuer's terms](https://letsencrypt.org/repository/) before sending `"acceptTerms":true`. The example below is for a fresh server. **A configuration PUT replaces the entire authority list** and affects all addresses that use it. On an existing server, edit the `configuration` object returned by GET and preserve the other authorities.

```bash
curl -u admin -X PUT "$admin/api/https/configuration" \
  -H 'Content-Type: application/json' \
  -d '{"authorities":[{"id":"letsencrypt-staging",
       "directory":"https://acme-staging-v02.api.letsencrypt.org/directory",
       "acceptTerms":true,"ipProfile":"shortlived","checkDns":true}]}'
```

Set `address` to a DNS name or public IP you control. Omit the scheme, port and path. For example, replace `app.example.com` with your domain, an IPv4 address or an unbracketed IPv6 address. Keep `ipProfile` set to `shortlived` for Let's Encrypt IP certificates.

```bash
address=app.example.com
curl -u admin -X PUT "$admin/api/domains/$address" \
  -H 'Content-Type: application/json' \
  -d '{"https":"automatic","redirectHttp":true}'
curl -u admin "$admin/api/domains/$address"
curl -u admin "$admin/api/https/logs?address=$address&limit=50"
```

A 202 response means work is pending. Repeat the two GET requests to follow the order until the address is `active`. Pine answers HTTP-01 challenges before app routing and redirects. Validation can succeed before the first app deployment. Until you deploy the app, HTTPS requests can return HTTP 503. Browsers will warn about the untrusted staging certificate. Wildcards and DNS-01 validation are unsupported.

### Switch to production

After staging succeeds, review the production terms. On the fresh server from the example, replace staging with the production authority below. Keeping both in the list permits fallback to a staging certificate. If you want to supply a contact, add an `email` field to the authority.

```bash
curl -u admin -X PUT "$admin/api/https/configuration" \
  -H 'Content-Type: application/json' \
  -d '{"authorities":[{"id":"letsencrypt",
       "directory":"https://acme-v02.api.letsencrypt.org/directory",
       "acceptTerms":true,"ipProfile":"shortlived","checkDns":true}]}'
curl -u admin "$admin/api/domains/$address"
```

The server stops selecting the staging certificate immediately. Once the production certificate is active, open the app's public URL, for example `https://app.example.com/` or `https://[2001:db8::7]/`. Repeat just the address PUT and status checks to add another name or IP.

### Change how an address is served

Use `PUT /api/domains/{address}` to replace the address policy. A 307 redirect from HTTP to HTTPS is sent only while a valid certificate is active and `redirectHttp` is true. Unconfigured hosts can still reach plain HTTP. Setting `"https":"off"` stops TLS selection and renewals for the address. Deleting the address also rejects further requests to that host. The cached certificate and cooldown history are retained. Deletion does not revoke the certificate or interrupt a running request.

For a DNS name, Pine chooses the certificate from TLS Server Name Indication (SNI). Most IP clients omit SNI. Pine tries the local destination IP first. Behind Docker or NAT, it can use the only configured IP or the single address marked with `"defaultForIp":true`. Multiple translated public IPs on the same socket cannot be distinguished reliably. Use distinct local destination addresses or separate instances in that case. Unknown DNS names never trigger an order.

## Admin API reference

Use the private admin connection described above. Send `Content-Type: application/json` with PUT and POST requests.

| Method and resource | Behavior |
|---|---|
| `GET /api/https/configuration` | Returns `configuration`, well-known `presets` (Let's Encrypt, staging, ZeroSSL) and any listener problem in `unavailable`. EAB secrets are redacted. |
| `PUT /api/https/configuration` | Accepts the inner `configuration` object. An empty authority list disables automated issuance and certificate selection. Remove explicit address references before removing an issuer. |
| `GET /api/domains` or `GET /api/domains/{address}` | Lists addresses or shows one. Includes policy, state, current certificate metadata, active issuer attempt, next attempt time and diagnostic message. |
| `PUT /api/domains/{address}` | Upserts a policy. Defaults to `{"https":"automatic","redirectHttp":true,"authorities":null,"defaultForIp":false}`. An ordered ID list overrides the global order. Use `"https":"off"` for HTTP only. Pending work returns 202 and a status URL. |
| `POST /api/domains/{address}/check` | Send `{}` to reload cached material and check scheduling. It never bypasses a cooldown. |
| `DELETE /api/domains/{address}` | Stops serving and scheduling that address. Returns 204. |
| `GET /api/https/logs` | Newest-first `entries`. Optional `address`, `limit` (1–500, default 100) and `before`. URL-encode the returned `before` cursor for the next page until it is null. A sparse filter can yield an empty page with a cursor. |

Encode an address as one URL segment. For example, `2001:db8::7` becomes `2001%3Adb8%3A%3A7`. A certificate covers one address. Identical writes, checks, reordering already allowed issuers and redirect changes reuse healthy certificates. Removing an authority from the eligible set stops selecting its certificates immediately.

### Acquisition options per authority

Copy a preset from GET to see all defaults. Presets are templates. Supplying an ID alone never selects an endpoint. Only configure trusted ACME directories.

| Fields | Meaning |
|---|---|
| `id`, `directory` | Unique ID and absolute HTTPS ACME directory URL. Each directory gets its own persisted account. |
| `acceptTerms`, `email`, `additionalContacts` | Explicit consent, optional email and extra contact URI array. Contact changes are sent at the next acquisition. |
| `checkDns` | Resolve DNS names locally before contacting the issuer. Enabled on the supplied presets, disabled by default on custom configurations. This cannot verify external routing. |
| `enableIp`, `ipProfile`, `dnsProfile`, `allowUnadvertisedProfile` | Whether to try IP orders, profiles by identifier type, and whether to allow a profile absent from directory metadata. Null selects the CA default. |
| `accountKey`, `certificateKey`, `accountRsaBits`, `certificateRsaBits` | ES256 (default), ES384, ES512 or RS256. RSA sizes 2048, 3072 (default) or 4096. Account key selection applies to initial registration. Each new certificate order gets a fresh key. |
| `eabKeyId`, `eabKey`, `eabAlgorithm` | External Account Binding when required, such as with ZeroSSL. Use an unpadded base64url secret and HS256, HS384 or HS512. Null or omitted secret preserves it for the same directory and key ID. Clear both fields to discard the secret. |
| `notBeforeOffsetSeconds`, `notAfterOffsetSeconds` | Optional requested validity offsets from order creation. The issuer controls actual lifetime and may reject custom dates. Leave null unless required. |
| `subject`, `preferredChain` | Optional CSR object with `countryName` (two letters), `state`, `locality`, `organization`, `organizationUnit`. Pine derives the SAN and any common name from the address. Preferred chain names a root offered by the issuer. |
| `useRenewalInfo`, `badNonceRetries`, `timeoutSeconds` | Use advertised ACME Renewal Information (default true), nonce retries (0–5, default 1) and total attempt timeout (30–600, default 180 seconds). |

These settings apply to subsequent orders. Do not change settings to force repeated production orders.

## Renewals, limits and troubleshooting

Pine checks due work on changes and every 30 seconds. It samples the issuer's suggested renewal window at acquisition and sends replacement information when supported. Otherwise it schedules at half of the actual lifetime for certificates lasting up to ten days and two thirds for longer ones. Keep the server running, including for [short-lived IP certificates](https://letsencrypt.org/2026/01/15/6day-and-ip-general-availability/). A failed renewal leaves the current valid certificate available.

Pine serializes attempts, reserves a durable slot before contacting an issuer and resumes recent pending orders. It limits each directory to ten attempts per rolling hour and backs off failures from 15 minutes to 12 hours with jitter. Rate limits pause the issuer for at least an hour. A later issuer retry deadline takes precedence. A crash leaves a 30-minute reservation. Repeated saves, restarts and deleting and re-adding addresses do not reset these protections. Issuers also enforce [limits](https://letsencrypt.org/docs/rate-limits/) across accounts, IPs and registered domains. Pine cannot know what other clients have spent.

Use `GET /api/https/logs` to inspect account reuse, order stages, HTTP status codes, challenge responses, retries, renewals, TLS selection and HTTPS responses. Event records omit private keys, EAB secrets, challenge proofs, request bodies and query strings. Traffic logging is buffered and reports overflow under load. Files rotate daily and at about 2 MB. Pine keeps up to 128 files by default (roughly 256 MB). Increase `--https-log-files` or archive older files if you need longer history.

- **Blocked** — check listener startup, issuer terms and IP eligibility. If a cached certificate is unreadable, repair the store and send `POST /api/domains/{address}/check` with a JSON body of `{}`.
- **Validation failed** — confirm DNS and reachability on port 80 from outside the server. Test all A and AAAA records. Preserve the Host header and the path `/.well-known/acme-challenge/`. A missing token normally returns 404.
- **Cooldown** — correct the underlying problem and wait until the next attempt time returned by the API. Keep the state directory. Use staging to test the fix.
- **TLS fails** — check the certificate validity, the selected issuer and the client's SNI or destination IP. An unknown name or a missing certificate closes the handshake. Pine does not generate a development certificate.
