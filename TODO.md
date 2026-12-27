## Bugs
- [ ] **`ioc2rpz:send_dns/3` return value is not uniform across transports.** Latent, not currently reachable — record it before the guards that hide it are relaxed.

  **What it returns.** Three different contracts depending on `#proto.proto`:

  | transport | success | failure |
  |---|---|---|
  | `tcp` (plain and TLS/DoT) | `ok` | `{error, Reason}` |
  | `udp` | `ok` | `{error, Reason}` |
  | `doh` | **`{ok, Pkt}`** | — never fails |

  The `doh` clause (`src/ioc2rpz.erl`, `send_dns(_Socket,Pkt,[Proto,_Args]) when Proto#proto.proto == doh`) does not send anything: it hands the packet back so `parse_dns_request/3` can return it to `ioc2rpz_doh:parse_dns/3`, which matches `{ok, Data}` and lets Cowboy serialise the HTTP response. For a single-message response that is the correct design, not a bug.

  **Why it is a problem.** Every caller that inspects the result compares against the bare atom `ok`, so `{ok, Pkt}` reads as "not a success":
  - `send_packets/20`, `PSize > ?DNSPktMax` clause: `if (SendStatus == ok) -> <next packet>; true -> <failure path> end`. `{ok,Pkt}` takes the failure path at every packet boundary, so the transfer would abort at the first 16 KB with `{error,{ok,Pkt}}` and (before v1.4.0.5) would have purged the zone's cache on the way out.
  - `send_cached_zone/8`: `case send_dns(...) of ok -> <recurse>; {error,Reason} -> ... end` — `{ok,Pkt}` matches neither clause, so a `case_clause` crash, even for a **single-packet** cached zone.
  - `process_dns_request/4`, the `send_zone/4` result: `case ... of ok -> CEF 201; {error,closed} -> CEF 131; {error,Reason} -> CEF 131 end` — same `case_clause`.
  - `add_sent_bytes/1` is not called on the `doh` path, so `out=` would always be reported as 0.

  **Why it is not reachable today.** Every zone-transfer dispatch clause in `process_dns_request/4` is gated on `Proto#proto.proto == tcp`: the RPZ clause (`QType == ?T_SOA orelse (((?T_AXFR andalso NSCOUNT == 0) orelse (?T_IXFR andalso NSCOUNT == 1)) andalso Proto#proto.proto == tcp)`) and the sample-zone clause (`MGMTIP andalso Proto#proto.proto == tcp andalso (?T_AXFR orelse ?T_IXFR)`). A DoH request can therefore only reach `send_SOA/10`, `send_txt_response/4`, `send_status/3` and `send_REQST/7` — all single-packet, all returning `send_dns/3`'s value straight to the DoH handler, which is exactly what `{ok,Pkt}` is for. AXFR/IXFR over DoH is silently answered as if the query type were not supported for that transport.

  **Fix direction — pick one:**
  1. *Make the intent explicit.* Answer NOTIMP (or REFUSED) for `?T_AXFR`/`?T_IXFR` when `Proto#proto.proto == doh`, in its own clause before the TCP-gated ones, and state in the docs that zone transfers are TCP/DoT only. RFC 8484 is one DNS message per HTTP request, so a multi-packet AXFR cannot be expressed anyway. Cheapest and it removes the trap.
  2. *Make the contract uniform.* Have the `doh` clause return `ok` and accumulate the packet (process dictionary, like the `?SentBytesKey` counter, or an explicit accumulator), with the DoH handler reading the accumulated response at the end. Only meaningful for a single-message response, so it does not actually enable AXFR over DoH — it just removes the special-case return value. Also call `add_sent_bytes/1` there so `out=` is populated.

  Either way add a regression test: DoH GET **and** POST of `AXFR`/`IXFR` for a cached multi-packet zone must produce a defined DNS response, not a `case_clause` crash and not an aborted transfer, and must leave `rpz_axfr_table` for that zone untouched.

- [ ] **Restore `ioc_md5` on startup and across config reloads.** Every restart, and every config reload, makes the next full update of EVERY cached zone rebuild it with a new serial, even when not a single indicator changed.

  **What happens.** `ioc2rpz:send_zone_live/9` decides whether a full update produced anything new by comparing the MD5 of the zone's indicator set (`IOC3`, masks excluded) with `Zone#rpz.ioc_md5`: `{cache, MD5} -> {updateSOA, ...}` keeps the serial and logs `Zone ... is the same`. That comparison only works if `ioc_md5` holds the previous build's hash, and two paths drop it:
  - *Startup.* `save_axfr_zone_info/2` (`src/ioc2rpz_db.erl`) persists `ioc_md5` in the `{axfr_rpz_cfg, Zone}` row, and `load_zone_info/1` → `load_axfr_zone_info/1` (`src/ioc2rpz_sup.erl`) returns it. But the `rpz` clause of `read_config3/8` matches it as `_Ioc_md5` (`src/ioc2rpz_sup.erl:517-518`) and the `#rpz{}` it builds (`:543`, and the 15-field clause that follows) never sets `ioc_md5`, so it is `undefined`.
  - *Reload.* `merge_rpz_stats/2` (`src/ioc2rpz_sup.erl:893`) carries `ioc_count`, `rule_count`, `serial`, `serial_ixfr`, `update_time`, `ixfr_update_time` and `ixfr_nz_update_time` from the pre-reload record onto the freshly parsed one, but not `ioc_md5`. A GUI "publish" triggers a reload, so this path runs whenever the configuration is pushed.

  **Impact.** For each cached zone, the first full update after a restart or reload rebuilds the whole AXFR packet cache, stamps a new serial, sends NOTIFY, and makes every secondary pull a full transfer of an identical zone. With large feeds (oisd, blocklistproject), that is a lot of pointless CPU and bandwidth at exactly the moment the node is busiest. It also hides feed staleness. Observed Sep 23-27, 2026: `adultfree`, `blocklist-malicious`, `blox-malicious` and `local` all showed serial `1790198400` (the first 21:20 run after the v1.4.0.6 deploy). All nine `blocklistproject_*` downloads returned the same size and MD5 for days, and Infoblox `combined.csv` had not changed since Aug 13. Earlier deploys, a few days apart, kept resetting those serials, so the feeds never looked old until the node ran 4 days without a restart. The same pattern showed again on 2026-09-28, after the v1.4.0.7 restart: `adultfree`, `blox-malicious`, `blocklist-malicious` and `local` were still on the startup-rebuild serial `1790550540` (read from `rpz_axfr_table`), while the other cached zones had moved on.

  **Fix.**
  1. Bind the loaded hash in both `load_zone_info` match clauses of `read_config3/8` and set `ioc_md5` in the `#rpz{}` constructors. Only for `Status0 == ready`: the `notready` clause and the `_` fallback must leave it `undefined`, because a zone with no usable cache has to be rebuilt.
  2. Add `ioc_md5 = Old#rpz.ioc_md5` to `merge_rpz_stats/2`.
  3. **Clear it wherever a rebuild is forced.** The MD5 covers only the indicator set, so a restored hash would turn a forced AXFR into `updateSOA` whenever the indicators happen to be the same. The zone would then never be rebuilt with its new settings. Set `ioc_md5 = undefined` together with `status = forceAXFR` for:
     - the `RPZ_UPD` entries in `read_config3([],reload,...)` (action, wildcards, sources, whitelist or keys changed; the `ets:update_element(... #rpz{status=forceAXFR})` line)
     - `maybe_force_source_axfr/4` (the source list or order changed; masks must be re-derived)
     - `track_state_changed/4` (tracking toggled; masks are excluded from the MD5 by design)
     - the `ioc2rpz-update` / forced-update management commands, if any of them go through the full-update path with a snapshot that still carries the hash

     Alternatively, make `send_zone_live/9` skip the `updateSOA` short-circuit when `Zone#rpz.status == forceAXFR`. That would be one change, and it would also cover any forced path missed above.
  4. Confirm `ioc_md5` survives `saveZones()` → restart for zones whose last update was `updateSOA` (that branch already writes it via `update_zone_rec/2`).

  **Tests.** Save a zone with a known `ioc_md5`, run `read_config3/8` startup and check that the record carries it. Also check that `merge_rpz_stats/2` copies it. Then check that a reload which changes `action` for a zone with an unchanged indicator set really rebuilds it (a new serial, NOT `updateSOA`).

  **Changes behaviour** (mark `[CB]` in the ChangeLog). Serials only move when indicators change, so after upgrading, a restart no longer makes every feed look freshly updated. Any serial-age "stale feed" alert on the community site will then show real upstream staleness. Before or together with this change, switch that alert to the last-check time (`update_time`) or to the source MD5.

- [ ] **Shutdown does not shut anything down.** `ioc2rpz_sup:stop_ioc2rpz_sup/0` (`src/ioc2rpz_sup.erl:52-57`) only logs and calls `ioc2rpz_db:saveZones()`; the `gen_server:stop(?MODULE)` line is commented out. Both callers report success while the node keeps serving: the DNS `ioc2rpz-terminate` command (`src/ioc2rpz.erl:627-628`) answers "ioc2rpz is terminating." and the REST `/api/v1/mgmt/terminate` endpoint (`src/ioc2rpz_rest.erl:274`) does the same. Note `gen_server:stop/1` would have been the wrong API anyway — `ioc2rpz_sup` is a supervisor. The fix is to save the DB, then stop the application (`application:stop(ioc2rpz)`) or the node (`init:stop/0`), and only answer once shutdown is actually under way. `ioc2rpz_proc_sup:stop_ioc2rpz_proc_sup/0` (`:35-38`) has the same wrong-API problem and has no callers at all — remove it or implement it properly. *(review item 8)*
- [ ] **Concurrent cache build: chunk packet numbers can collide.** Latent. Measured with about 3x headroom on current feeds (see below), but when it happens it is silent data loss.

  **What happens.** For `DBOp == cache`, the first-packet clause of `send_packets/20` (`src/ioc2rpz.erl`) splits the indicators with `ioc2rpz_fun:split(IOC, ?IOCperProc)`. The first 10000 are built in a spawned worker, and the rest recurse with `PktN+100`, so chunk N numbers its packets from `N*100`. Packets are stored by `write_db_pkt/2` under `{rpz, Zone, Serial, PktN, {parent, Pid}}`. `Pid` is the same builder for every chunk, so `PktN` is the only thing that separates chunks. A chunk that needs 100 or more packets therefore writes the same keys as the next chunk's first packets. `rpz_axfr_table` is an `ordered_set`, so `ets:insert` replaces the entry, and whichever worker writes last wins. The result is a zone missing records, with the loss depending on scheduling. `rule_count` and `ioc_count` still add up both chunks, the transfer still logs CEF 201, and the `ioc_md5` short-circuit keeps the broken cache until the indicators change.

  **What decides it.** The chunk size is counted in indicators, but the stride is counted in packets. 100 packets × `?DNSPktMax` (16383) is about 1.6 MB per 10000 indicators, or roughly 160 bytes per indicator on the wire. Long names (compression is reset for every packet), `wildcards`, and actions with local data (a long CNAME target, or several local records) raise the per-indicator size. So feed content, or a change to action or wildcards, can push a zone over.

  **Tripwire.** Since v1.4.0.6, the packet-boundary clause logs `... reached the next chunk's base ...` when `(PktN+1) rem 100 == 0` during a cache build. It only detects, it does not prevent. It also fires for the LAST chunk, where nothing follows and nothing is overwritten, so a hit from a zone's last chunk is a false alarm.

  **Findings (2026-09-28, production node).** No tripwire lines in 31 h of `docker logs`, a window that includes the startup rebuild of every cached zone. Most packets used by any single chunk (current serial):
  `blocklist-malicious` 34, `adultfree` 32, `dga`/`phishing`/`oisd-full`/`oisd-nsfw`/`phishtank` 30, `certpl`/`hblock` 28, `oisd-basic` 27, `bforeai`/`malicious` 26, `blox-malicious` 24, everything else 6 or fewer. The worst case is about 55 bytes per indicator, about a third of the limit. Enabling wildcards alone would not close the gap, because `*.name` reuses the name through a compression pointer. Only a long local-data action could.

  Measured on the live node with the query below. It reads keys only, and each value + 1 is the most packets any chunk of that zone/serial uses:
  ```sh
  sudo docker exec <container> sh -c 'export IO2Cookie=$(tr "\0" "\n" < /proc/1/environ | sed -n "s/^IO2Cookie=//p"); /opt/ioc2rpz/_build/default/rel/ioc2rpz/bin/ioc2rpz eval "ets:foldl(fun({{rpz,Z,S,N,_},_},M) -> maps:update_with({Z,S},fun(X)->max(X,N rem 100) end,N rem 100,M); (_,M) -> M end, #{}, rpz_axfr_table)."'
  ```

  **Fix.** Put the chunk index in the key, e.g. `{rpz, Zone, Serial, {ChunkN, PktN}, Parent}`. `ordered_set` still orders the packets correctly, and the stride goes away, so feed content no longer matters. Update the match patterns in `read_db_pkt/1`, `delete_db_pkt/1`, `delete_old_db_pkt/1` and `discard_partial_cache/2`, remove the tripwire, and check how `saveZones()`/`loadZones()` handle a cache saved with the old key shape (the simplest option is to drop it and force an AXFR on first start). A cheaper alternative is a stride derived from the worst-case indicator size (names under 253 bytes, ×2 for wildcards, plus the action data), for example 1000, but that is still a bound that depends on content. Test: build a cache with `?IOCperProc` lowered so that a chunk needs more than one stride of packets, and check that every indicator is present in `read_db_pkt/1`.

- [ ] Zone update can be triggered twice (Serial is the same) which leads to duplicate packets in the rpz_axfr_table. A workaround was implemented in read_db_pkt function to ensure that only one set of packets is passed but it impacts performance. 
- [ ] Check zone refresh time when the SOA record is requested (different vs axfr)
- [ ] Take a look on the bugs mentioned in REST section
- [ ] If a TSIG is not auth. different responses on SOA and AXFR
- [ ] If a source was removed, RPZ will fail - add validation/clean up

## Core / DNS
- [ ] If connection was closed by remote server - log that instead of "success"
- [x] DNS requests rate limiting
- [ ] Ratelimit params to config
- [ ] Sample zone is broken. *Partly fixed:* `send_sample_zone/9` built the non-TSIG response with `Rules/binary` although `Rules` is a list, so it always raised `badarg` (found by dialyzer). Verify end to end: AXFR of `sample-zone.ioc2rpz` with and without TSIG
- [ ] If IXFR source not set or equal AXFR - get removed records for IXFR
- [ ] Force RPZ, Source refresh
- [ ] RPZ from RPZs
- [ ] simple permissions model
- [ ] REST API rate limiting
- [ ] HotCache optimization if refresh time less than hotcache storage time
- [ ] Zone update - flush hot cache
- [x] Enforce domain validation. Discard indicators with wrong chars
  - [ ] (ioc2rpz:clean_labels). Performance should be validated.
- [ ] , A and AAAA requests. Optional A/AAAA support is added to be able to access the server via unique hostnames. In that case ioc2rpz behaves as an authoritative server
- [ ] RPZ storage type: ets, mnesia
- [ ] Mnesia for storage (and auto creation)
https://github.com/ChicagoBoss/ChicagoBoss/wiki/Automatic-schema-initialization-for-mnesia
- [ ] Redo AXFR logs
- [ ] Access to the hotcache and the cfg_table via FUNs
- [ ] (1) Terminate updating zones during config reload
- [ ] (1) Clean up the code & add comments
- [ ] Logs level startup config
- [ ] Check delete in ioc2rpz: rpz_hotcache_table/pkthotcache

- [ ] Distributed configuration
- [ ] Wait while a remote server confirms receiving a notification
- [ ] (2) EDNS0 Support: DNS Cookie, edns-tcp-keepalive, NSID
- [ ] (3) Memory optimization for huge zones (erl -pa ebin +MEas bf ?????)
- [ ] DoD https://tools.ietf.org/html/draft-ietf-dprive-dnsodtls-06

- [ ] EUnit Tests for main funs.
- [ ] Handle RPZ update if one of a sources is not availble or a recent update returned significatnly low number of indicators

## Sources
- [ ] Simultanious source downloads
- [ ] Add source PostreSQL, MySQL via "shell:"
- [ ] RPZ action per source
- [ ] (2) Source based on files check by mod.date and size -> read by chunks

- [ ] ioc type in config
- [ ] max file size
- [ ] RPZ action
- [ ] NS type
- [ ] lowcase optimization option
  - [ ] (1) IOC to lowercase - check memory usage impact (in ioc2rpz_conn)
- [ ] spawn processes
- [ ] Hot cache optimization depending on RPZ refresh time and source usage in multiple feeds
- [ ] Cache optimization for huge zones
- [ ] Statistics table


## RPZ
- [ ] warm cache in mnesia
- [ ] Monitor significant drop in # of IoCs and if detected - postpone an update to 1 - 3 IXF cycles or specified time
- [ ] RPZ by source intersection
- [ ] Max # of IOCs
- [ ] Catalog zones
- [ ] Statistics per zone (# records, last update, # AXFR, # IXFR, last axfr update time, avg axfr update time, last ixfr update time, avg ixfr update time)
- [ ] RPZ behavior: ignore unreachable sources, use old data for unreachable sources, do not update the zone
- [ ] Additional local records: ptr, srv, mx etc
- [ ] RPZ transfer rate limiting

- [ ] (2) FDateTime,ToDateTime,FDateTimeZ,ToDateTimeZ + support them for AXFR  
[:FDateTime:] = "2017-10-13 13:13:13", [:FDateTimeZ:] = "2017-10-13T13:13:13Z"  
[:ToDateTime:] = "2017-10-13 13:13:13", [:ToDateTimeZ:] = "2017-10-13T13:13:13Z"

## Servers
- [ ] Enforcement max # of IOCs
- [ ] Secondary DNS via MNESIA and distributed

## REST
- [ ] MGMT via REST API
  - [ ] Statistics per source, RPZ, performance
  - [ ] Bug RPZ stats after reload config
- [ ] Bug in cowboy. Can not send 501 in "catch all"

## Configuration

## Management
- [ ] DNS health check requests
- [/] Disable MGMT via DNS (update ioc2rpz.gui first) - default behaviour

## Build / packaging
- [ ] **Run the container as non-root properly.** v1.4.0.5 added `USER ioc2rpz`, and v1.4.0.7 reverted it (the `USER` line is commented out in the `Dockerfile`, the user is still created). Re-enable it only together with ALL of the following. Otherwise it breaks REST/DoT again, silently.

  **What broke (Sep 2026, io2core-de1).** The container ran as `uid=100(ioc2rpz) gid=101(ioc2rpz)`. The mounted `/opt/ioc2rpz/ssl/ioc2rpz.net.cert` and `.key` were `root:root` with mode `0400`. Erlang `ssl` reads certfile/keyfile per connection, not in `ssl:listen/2` or at ranch listener start. So the REST (8443) and DoT (853) listeners started normally, and every handshake then failed before the ServerHello. The server closed TCP without sending an alert (`curl: (35) ... SSL_ERROR_SYSCALL`). `ranch:handshake/2` drops the error without logging it, and ioc2rpz logged nothing. Plain DNS on 53 was unaffected, so the container passed its HEALTHCHECK.

  **To do:**
  1. *Pin the UID/GID* in the `Dockerfile`: `addgroup -S -g <GID> ioc2rpz && adduser -S -u <UID> -G ioc2rpz ...`. Today `adduser -S` takes the next free system ID of the base image (100/101 on `erlang:27-alpine` now), so it can change with any base-image update, and a host-side `chown` would silently stop matching. Pick an ID unlikely to exist on hosts (e.g. 10053) so it does not collide with a real host account that would then be able to read the key. Consider build args (`ARG IOC2RPZ_UID`) so operators can match an existing host group.
  2. *Check TLS files at startup.* Before starting the REST, DoH and DoT listeners (`ioc2rpz_proc_sup:cowboy_tls_childspecs/4`, `tls_listen_opts/0`), `file:read_file/1` the certfile, keyfile and (if set) cacertfile. If one is unreadable, log an error naming the file, the reason (`eacces`, `enoent`, ...) and the running UID/GID, and emit a CEF event. Better still, parse the files (`public_key:pem_decode/1`, non-empty), so a readable but corrupt or empty file is caught too. Then either do not start that listener (consistent with the existing "no certificate configured" path) or start it and keep logging. Decide which, and document it.
  3. *Also check the other volumes at startup.* The config file (`cfg`) must be readable, and `db/` must be writable: `saveZones()` writes there, and a failure would only surface at the next restart as lost zone state. Log clearly if either check fails.
  4. *Surface handshake failures.* Something like a ranch/cowboy `stream_handlers` hook or an `ssl` `log_level` setting, so a listener that resets every connection leaves a trace, rate-limited.
  5. *Document* in README (Docker section) and ChangeLog (`[CB]`): the UID/GID; how to prepare host files (`chown <UID>:<GID>` or `chgrp <GID>` + `chmod 0440` on the key; `db/` writable); that renewal/copy scripts (certbot deploy hooks and the like) must re-apply ownership, because they recreate files as `root:root`; and that `--user 0` is the escape hatch.
  6. *CI:* extend the Docker job in `.github/workflows/ci.yml` to start the image with a root-owned 0400 key mounted and assert that the startup check reports it. Then start it with a correctly owned key and assert that `curl -k https://127.0.0.1:8443/` completes a handshake.

- [ ] **Dead code reported by xref (`locals_not_used`).** These local functions are unreachable in a release build. Some were only ever reached from EUnit tests, which no longer compile into release beams, so they are now genuinely dead: `ioc2rpz:bin_to_hexstr/1`, `ioc2rpz:hexstr_to_bin/1,2`, `ioc2rpz:domstr_to_bin/1`, `ioc2rpz:gen_txt_rec/1`, `ioc2rpz:remove_WL/2`, `ioc2rpz_db:get_allzones_info/1`, `ioc2rpz_fun:z_split/2,3`, `ioc2rpz_rest:rest_terminate/2`, `ioc2rpz_sup:update_all_zones_inc/1`. Delete them (or wire up the ones that were meant to be used — `update_all_zones_inc/1` looks like an intended feature), then re-enable `locals_not_used` in `{xref_checks,...}` so CI catches the next one. See `rebar3 xref --extra_checks="[locals_not_used]"`.
- [ ] **`{dev_mode, true}` in the relx section of `rebar.config` (`:15`).** A plain `rebar3 release` therefore produces a symlink farm pointing back into `_build/default/lib`, which is not relocatable — the release directory cannot be copied or archived and used elsewhere. The Dockerfile happens to hide this by overriding it (`rebar3 release -d false`), so the broken default is easy to miss. Flip the default to `false` and move `dev_mode` into a `dev` profile for anyone who wants the fast local iteration loop. *(review item 15)*
- [ ] **Dialyzer warnings (55), CI step is non-blocking until they are gone.** Fixed so far: the `ioc2rpz_fun:ip_in_list/2` spec (it said `inet:ip_address()` tuples, but every caller passes a string, so dialyzer treated each call as non-returning and reported ~15 false "will never be called"), the SERVFAIL header in the `QDCOUNT /= 1` clause of `parse_dns_request/3` (2-bit segments with binary values, so `badarg` instead of a response), and the sample-zone `Rules/binary` crash. What is left:
  - *mnesia clauses* (`ioc2rpz_db`, `ioc2rpz_sup`, about 30): unreachable because `?DBStorage` is the compile-time constant `ets`. Remove them or wrap them in `-if(?DBStorage == mnesia)`. The `mnesia:*` "Unknown function" warnings go away with them, or add `mnesia` to `plt_extra_apps`.
  - *Dead code*: the functions in the xref item below, plus `ioc2rpz_db:tab2file/3` and `ioc2rpz_conn:clean_feed_bin/2,3` (not called anywhere, and its `conv_t2i(EXP)/binary` would crash, since `conv_t2i/1` returns an integer).
  - *Impossible patterns*: `gen_tcp:close/1` `{error,_}` (`ioc2rpz.erl:181`), `badTSIGposition` (`:803`), the `{_,json}`/`{_,txt}` fallbacks and `{error,_}` clauses in `ioc2rpz_rest`, `{Name,Value}` at `ioc2rpz_rest.erl:641/644` (check that one: dialyzer says the argument is always a list, so the clause may be wrong rather than redundant), `[]` clauses at `ioc2rpz_fun.erl:930` and `ioc2rpz_sup.erl:1426`, `{Error,Msg}` at `ioc2rpz_sup.erl:1657`, and the `false == true` guards at `ioc2rpz_db.erl:708/721`.

  Then remove `continue-on-error` from the Dialyzer step in `.github/workflows/ci.yml`.
- [ ] **Deprecated `catch Expr` (OTP 29 compiler warning).** OTP 29 deprecates the old `catch Expr` expression (not `try ... catch ... end`) and warns `'catch ...' is deprecated; please use 'try ... catch ... end' instead.` A later OTP release may make it an error, which would break the build on the next base-image bump. The code builds and all EUnit tests pass on OTP 29 today. There are 13 occurrences. One is in production code, and the other 12 are in EUnit test code, so they only show in `rebar3 eunit` / `rebar3 as test compile`, not in `rebar3 compile`. Line numbers are as of `dev` at `74400b3`:

  | File:line | Function | Code |
  |---|---|---|
  | `src/ioc2rpz_fun.erl:127` | `safe_fwrite/3` (**production**) | `catch io:fwrite(Dest, "ioc2rpz logging error ...", ...)` in the `catch` clause of the `try` |
  | `src/ioc2rpz.erl:3088` | `rl_limits_test_/0` setup | `catch ets:delete(cfg_table)` |
  | `src/ioc2rpz.erl:3089` | `rl_limits_test_/0` cleanup | `catch ets:delete(cfg_table)` |
  | `src/ioc2rpz_db.erl:840` | `setup_ixfr_table/0` | `catch ets:delete(rpz_ixfr_table)` |
  | `src/ioc2rpz_db.erl:844` | `teardown_ixfr_table/1` | `catch ets:delete(rpz_ixfr_table)` |
  | `src/ioc2rpz_rest.erl:710`, `:715` | `get_tkey_zones_test/0` | `catch ets:delete(cfg_table)` (before and after) |
  | `src/ioc2rpz_rest.erl:734`, `:739` | `get_tkey_zones_untracked_test/0` | `catch ets:delete(cfg_table)` (before and after) |
  | `src/ioc2rpz_sup.erl:1739` | `update_zone_rec_test/0` | `catch ets:delete(cfg_table)` |
  | `src/ioc2rpz_sup.erl:1766` | `claim_zone_for_update_test/0` | `catch ets:delete(cfg_table)` |
  | `src/ioc2rpz_sup.erl:1998` | `read_config_rpz_test_/0` setup | `catch ets:delete(rpz_axfr_table), catch ets:delete(rpz_ixfr_table)` |
  | `src/ioc2rpz_sup.erl:2002` | `read_config_rpz_test_/0` cleanup | same two calls |

  **How to fix:**
  - `safe_fwrite/3`: the fallback write must still never raise, so wrap it in its own `try`: `try io:fwrite(Dest, "...", [...]) catch _:_ -> ok end`. Keep the trailing `ok`.
  - The test-only `catch ets:delete(T)` calls only exist to ignore the `badarg` raised when the table is not there. Replace them with one helper rather than 12 inline `try` blocks, e.g. `delete_table(T) -> case ets:whereis(T) of undefined -> ok; _ -> ets:delete(T), ok end.` (`ets:whereis/1` is OTP 21+). Put it in `ioc2rpz_fun` under `-ifdef(TEST)` and export it there, or add a small copy in each test section. `try ets:delete(T) catch error:badarg -> ok end` works too. Do not use a blanket `catch _:_`, which would also hide real test failures.
  - Do not silence the warning with `nowarn_deprecated_catch` in `erl_opts`. That only postpones the break.
  - Verify on OTP 29: `rebar3 as test compile 2>&1 | grep -c "'catch ...' is deprecated"` must print `0`, and `rebar3 eunit` must pass on OTP 25 and 29.

  **Dependencies (not our code, fix by upgrading):** `ranch` 1.8.0 has the same warning (`ranch_conns_sup.erl:80`, `catch erlang:send(...)`), and `cowboy` 2.12.0 warns about a variable exported from a tuple (`cowboy_http2.erl:605`, `RespHeaders0`), a different deprecation of the same kind. Both are pulled in through `{deps, [{cowboy, "2.12.0"}]}` in `rebar.config`. On hex.pm, cowboy 2.21.0 is the latest (it requires cowlib >= 2.22.0 and ranch >= 1.8.0, < 3.0.0), and ranch 2.4.0 is the latest. Check whether those releases clear the warnings. Upgrading is a separate change: ranch 2.x changed its API, and `ioc2rpz_proc_sup` calls `ranch:child_spec/5` for the REST/DoH listeners. Retest REST, DoH and DoT, then refresh `rebar.lock`.
- [x] ~~`sys.config.src` `${IPv4}`/`${IPv6}`/`${CONF}` substituted at BUILD time, so runtime `ENV` has no effect~~ — **investigated, not an issue.** relx ships `sys.config.src` into the release (`releases/<vsn>/sys.config.src`, with no generated `sys.config` beside it) and the extended start script templates it at BOOT. Runtime `ENV` does take effect for all of `IPv4`/`IPv6`/`CONF`/`DB`/`CD`/`NODE_NAME`, and there is no inconsistency between them. Verified against a built release and a running container (the log line `Env ip4: ... conf: ... db: ... cwd: ...` reflects the container's environment). Recorded here so it is not re-raised. *(review item 19)*

## Security review (2026-09-28)
Code review only: nothing was exploited or run. The high items were checked against the code, and line numbers are approximate. Not scheduled. Confirmed OK, so do not re-raise: HTTPS source verification (`verify_peer` + hostname check), constant-time MAC/password compare, TSIG algorithm pinned to the key, truncated MACs rejected, no atoms created from input, compression pointers never followed, REST ACL uses the socket peer (not `X-Forwarded-For`), UDP response cap.

### DNS (unauthenticated, reachable on 53/853)
- [ ] **Crafted requests crash the TCP/DoT worker; enough crashes take the listener down.** All of these happen after rate limiting and need no key:
  - `parse_rr/6` has no fallback clause, so counts that do not match the data (trailing bytes, truncated records) raise `function_clause`/`badmatch`.
  - A TSIG record that is not last returns `{badTSIGposition,[],[]}` (a 3-tuple) into the 5-tuple match in `process_dns_request/4`, so the FORMERR branch for it is unreachable.
  - `ANCOUNT /= 0` matches no `process_dns_request/4` clause.
  - ~~Bad MAC on a zone request: `validate_REQ/9` returns `{badmac,[]}` and the zone branch passes `TSIG1` (= `[]`) to `send_TSIG_error(badmac,...)`, which reads `TSIG#dns_TSIG_RR.name` and crashes instead of answering BADSIG. Needs only a key name, not the key.~~ Fixed in v1.4.0.8: `validate_REQ/9` returns `{badmac,TSIG}`.

  Workers are `transient` under `simple_one_for_one, 1000, 60` (`ioc2rpz_proc_sup.erl:71`), so more than 1000 crashes in 60 s kill `tcp_sup` together with every running AXFR. Each crash also writes a crash report that includes the packet. Fix: wrap `process_dns_request/4` in `try/catch` and answer FORMERR, have `parse_rr` return `{error,_}`, return a 5-tuple for `badTSIGposition`, pass `TSIG` (not `TSIG1`) on the badmac path, and make the workers `temporary`.
- [ ] **EDNS parse before rate limiting, with per-record logging and a quadratic loop.** `edns_udp_size/3` runs `parse_rr` before `check_rate_limit/3` (`parse_dns_request/3`). One spoofed 64 KB UDP packet with about 5900 minimal records produces about 5900 `Got unsuported RR` log lines plus O(n²) `RR ++ [X]` work, with no rate limit applied. The same parse runs again in `process_dns_request/4`. Fix: cap NSCOUNT+ARCOUNT (FORMERR above a small number), scan only for the OPT record without logging, accumulate with `[X|RR]` and reverse at the end, and move the "unsupported RR" message to debug.
- [ ] **No idle timeout on accepted TCP/DoT connections, and no send timeout.** A connection that sends nothing, or 1 byte (which falls into the catch-all `handle_info`), keeps its worker and FD forever. Each accept also spawns another acceptor, so this runs until FDs run out (`emfile`), and then legitimate AXFR fails. A client that stops reading mid-AXFR blocks `gen_tcp:send` indefinitely. Fix: gen_server timeout after accept, `{send_timeout,5000},{send_timeout_close,true}`, a per-IP/global connection cap, and consider `{packet,2}` (a TCP segment split today is parsed as a whole message).
- [ ] **Logging and replies not covered by rate limiting.** CEF 101 (≤12 bytes), 501 (source port 53/853), 109 (QR=1), and the `QDCOUNT /= 1` clauses (the SERVFAIL clause echoes the whole `Rest`) log and/or answer with no rate limit. Over the limit, every request still writes CEF 429 and gets REFUSED. Fix: check the aggregate `{Rip}` bucket first in every branch, drop silently when over the limit, log 429 once per key per window, and drop `QDCOUNT /= 1` without answering.
- [ ] **UDP listener has no backpressure.** `{active,true}` plus `spawn` per packet (`ioc2rpz_udp.erl`), and each spoofed source creates a `rate_limits` entry kept for up to one window. Fix: `{active,N}` re-armed on `udp_passive`, shed load above a process count, and cap the rate-limit table size.
- [ ] **Zones without keys can be transferred by anyone, and zone names can be enumerated.** If a zone has no `akeys`/key groups, any IP can AXFR it over TCP. SOA over UDP distinguishes unkeyed zone (answer), keyed zone (REFUSED) and unknown zone (NOTAUTH). Fix: optional per-zone IP ACL, an option to require a key for AXFR, and the same REFUSED for "no such zone" and "not authorised".
- [ ] **Management over DNS is IP-only when no management keys are configured** (the `noauth ->` branches, e.g. `ioc2rpz-terminate`). ACL IPs are also exempt from rate limiting, so repeated `force AXFR` requests each spawn a full update, and a spoofed ACL source over UDP bypasses the limiter. Fix: refuse management commands when MKeys is empty (or add a config flag), apply the exemption to TCP only, and single-flight forced updates per zone.
- [ ] **TSIG time window is chosen by the client, and there is no replay protection.** `RTimeL/H = time ∓ fudge` (`validate_REQ/9`), and fudge can be up to 65535 s (about ±18 h). A captured signed management request can be replayed for that long. Fix: server-side bound (`min(Fudge,300)`), a (key, time, MAC) replay cache, and the 4.5.2 BADTIME TODO in the code.
- [ ] **CEF extension injection.** qname, TSIG key name, REST username and path are logged with `~p`, which does not escape `=` or `\`, so a label like `x src=10.0.0.1` forges fields. Also, `cmd=~s` in CEF 150/151 can contain newlines. Fix: a `cef_escape/1` (`\`→`\\`, `=`→`\=`, CR/LF→`\r`/`\n`) and `~s`.
- [ ] Minor: TSIG key and algorithm names are compared case-sensitively. `<<QDCOUNT:2,...>>` in the `send_zone` calls builds 2-bit fields (garbage, not a crash). `parse_rr(0,0,<<>>,RR,RAWN,SOA)` has SOA/RAWN in swapped argument order compared with its callers, so check the effect on IXFR serial and the MAC. A full `section=~w` dump (up to 64 KB) is logged per failed `parse_rr`.

### `shell:` / feed sources
- [ ] **`shell:` validation can be bypassed.** `validate_shell_executable/1` (`ioc2rpz_fun.erl`) checks the raw first token, but `/bin/sh` removes quotes and expands `${}` and globs before it runs. Examples that pass: `/bin/r''m`, `/bin/${X:-sh} -c ...`, `/???/b?sh`, unlisted wrappers (`/usr/bin/timeout 9 /bin/sh`, `nice`, `stdbuf`, `python3 -c`), and allowlisted tools that execute or write (`awk 'BEGIN{system("id")}'`, `gawk -f`, `sort -o /path`, `uniq in /path`, `sed 'w /path'`/`sed -i`, `awk '{print > "/x"}'`, `/usr/bin/curl -o/-K/-T`). The attacker needs control of the config (or the GUI), and the container runs as root. Fix: stop passing a string to `sh`, and run each pipeline stage with `open_port({spawn_executable,Path},[{args,...}])` against an explicit operator allowlist of full paths. At minimum, reject quotes, `\`, `$`, `*`, `?`, `[`, `{` in the executable token and drop awk/sed from the bare-name allowlist. Update the docs to say that `shell:` means code execution.
- [ ] **No size limit on feed data.** `os:cmd/1` runs without `max_size` (`?ShellMaxRespSize` is defined but unused, and 2 GB is far too large anyway), and `httpc` buffers the whole body. `os:cmd` returns a char list, so memory use is about 16× the feed size. Every non-matching line is logged in full (`Bad IOC`). Fix: `os:cmd(Cmd, #{max_size => ...})`, `httpc` `{stream,...}` with a byte cap or a Content-Length check, and rate-limited or truncated bad-line logging.
- [ ] **One malformed date in a feed aborts the whole zone update.** `conv_t2i/1` calls `binary_to_integer` on regex captures. `badarg` kills the `clean_feed` worker, and `w_clean_feed` then aborts the update for every source in the zone. Fix: `try ... catch _:_ -> 0`, plus `calendar:valid_date/1`.
- [ ] **ReDoS.** User regexes are compiled at pull time with no `match_limit`, all chunks run concurrently, and `validateCFGSrc/1` is a no-op. Fix: `{match_limit,...}`/`{match_limit_recursion,...}` in `re:run`, compile/validate at config load, and a line-length cap.
- [ ] **No sanity checks on feed entries.** A line `com` (with wildcards, `*.com`) or `0.0.0.0/0` is accepted (the IP regex allows `/0`-`/999`). A compromised feed can block a whole TLD for every consuming resolver. Fix: reject single-label and public-suffix names, prefixes shorter than /8 (v4) or /32 (v6), and names over 253 bytes. Consider a per-source minimum prefix. (Related: "Monitor significant drop in # of IoCs".)
- [ ] **`file:` path guard only blocks `..`.** Absolute paths and symlinks are accepted (`file:/etc/shadow`, the config file itself), and with `regex none` their lines are served over AXFR. Fix: resolve the real path and require it to be under a configured feeds directory.
- [ ] Minor: http→https redirects skip the custom TLS options, so set `{autoredirect,false}` or allow https-only sources. `public_key:cacerts_get()` may throw if there is no CA store (unverified). All sources share the default `httpc` cookie jar. `ftp:/` sources are routed to `httpc`, which cannot handle FTP.

### REST (8443) / DoH
- [ ] **Unauthenticated crash before the ACL check.** `cowboy_req:parse_header(<<"authorization">>, Req)` is evaluated together with `MGMTIP` (`ioc2rpz_rest.erl:103`), so `Authorization: Basic !!!` or an unknown scheme from any IP returns a 500 with a crash report, and no CEF 145 is logged. Fix: check the ACL first, and wrap the parse in `try` so a failure counts as an auth failure (CEF 141).
- [ ] **State-changing actions are GETs (CSRF).** terminate, reload_cfg, update_tkeys, update, cache clear/load all run from the GET content callback. An admin browser on an ACL'd IP with cached Basic credentials can be made to call them. Fix: POST only for mutating routes (per-route `allowed_methods`, action in `content_types_accepted`), or require a custom header.
- [ ] **REST password is the base64 TSIG key, and failed logins are not rate limited.** One leaked credential works for both REST and DNS. Fix: separate REST credentials, and throttle failures per IP via `check_rate_limit/3`.
- [ ] **REST ignores the configured bind address.** `init([Proc,_IPStr,_Proto])` in `ioc2rpz_proc_sup.erl`, so no `{ip,...}` in `socket_opts`. Fix: pass `IPStr`/`Proto` as `open_tls_sockets` does.
- [ ] **Double reply crashes handlers.** `{Body, cowboy_req:reply(520, Req)}` (rest.erl ~187/199/276/334) and DoH `{normal, cowboy_req:reply(400|413,...), State}`: cowboy_rest replies again and exits. The `/` route (`[root]`) has no `srv_mgmt` clause. Fix: `{stop, cowboy_req:reply(...), State}`, and map `root` to `catch_all`.
- [ ] **Unescaped input in JSON responses and invalid JSON** (`:source`, `:ioc`, `tkey` via `~s`; `~p` binaries in `parse_feeds`). Fix: `ioc2rpz_fun:json_escape` everywhere.
- [ ] **More input crashes (authenticated):** `{ok,_} = domstr_to_bin(TKey,0)` with a label over 63 bytes (rest.erl ~547), and a repeated `?type=` makes `Type` a list. An empty `tkey` becomes `<<0,0>>` and matches every zone. Fix: validate and return 400.
- [ ] **No single-flight on update endpoints.** Each `update/all_rpz` / `update/:rpz` / `cache/sources/load/all` spawns another full update.
- [ ] **TLS/listener hardening:** set `honor_cipher_order`, `client_renegotiation false`, and explicit `max_connections` / `idle_timeout` / `request_timeout`. Drop `'tlsv1.1'` from `get_tls_versions/1`. Stats expose `node()`.
- [ ] **DoH (listener disabled today):** POST is broken (the `content_types_accepted` callback returns a binary), a repeated `dns=` crashes `base64url_decode`, and every request is logged in full with `~p`. Fix all of these before enabling DoH.

### Packaging / runtime / CI
- [ ] **Erlang distribution is not bound to loopback** (`config/vm.args`: `-sname` with no `inet_dist_use_interface`, no `ERL_EPMD_ADDRESS`, no port range). The random cookie makes this exposure rather than RCE. Fix: `-kernel inet_dist_use_interface {127,0,0,1}`, `ERL_EPMD_ADDRESS=127.0.0.1`, a fixed dist port range, and fail at startup if the cookie is empty.
- [ ] **Zone DB is loaded even when `?SaveETS == false`.** `init_db/3` calls `loadZones/1` unconditionally, and `ets:file2tab` decodes with plain `binary_to_term`. Anyone who can write to `db/` can plant zone content. Fix: guard on `?SaveETS`, check owner/mode before loading, and write the files 0600.
- [ ] **`include` has no depth or cycle check** (`read_config3/8`). A self-include hangs startup or reload. Fix: a visited set and a max depth.
- [ ] **Container runs as root, and `/opt/ioc2rpz` is owned by the service user** (the release could overwrite its own beams). See "Run the container as non-root properly": the code should be root-owned and read-only, with only `db/`/`log/` writable.
- [ ] **CI hardening:** pin actions by commit SHA (Dependabot can maintain them), move `packages: write` to the jobs that push, and pass `github.ref` through `env:` instead of interpolating it into `run:` in `docker.yml`.

## Unsorted
- [ ] Switch from IXFR cache to Sources cache. IXFR cache allows you to support less zone updates but IOCs can be stored multiple times. Sources cache will contain duplicate IOCs from the same source but RPZs will be updated more frequently (looks like it is not bad).
  - [ ] (3) Share IOC between the feeds in IXFR table (do not forget about different whitelists)

## Other/optimization TODO
- [ ] (1) Do not cache expired IOCs if ExpDateTime<Serial_IXFR / update ExpDateTime if exists
- [ ] (1) Check zones IXFR update from multiple sources




## Source failure handling & graceful degradation (was dot-reliability-fix task 24)

> Moved out of the `dot-reliability-fix` spec because the original "task 24" was
> framed as a one-line bug fix (`{ok,<<>>}` → `{error,{http_status,Code}}`) but the
> real problem is a design/behavior decision that needs an explicit degradation
> policy. Captured here so it isn't lost. **Not scheduled.**

### Background — what the code does today

- `ioc2rpz_conn:get_ioc/2` already **retries** failed downloads: `?Src_Retry` = 3
  attempts, `?Src_Retry_TimeOut` = 3s apart, `?SourcePullTimeout` = 5 min per attempt.
  So a source returning nothing has already been retried, not dropped on first hiccup.
- **Retry asymmetry:** retries only cover the `{error, Reason}` branch (connection
  refused / timeout / remote close). A *valid* non-200 HTTP response (403/500/503 page)
  hits the `{ok,{{_,Code,_},...}}` clause, which returns `{ok,<<>>}` immediately with
  **no retry**. TCP-level failure → 3 tries; HTTP 503 → 1 try. Inconsistent.
- Non-200 currently returns `{ok,<<>>}`, which `get_ioc/3` treats as a *successful*
  download of zero indicators (logs "got 0 indicators").
- In `ioc2rpz:mrpz_from_ioc/4`, when an **expired** cached source fails to refetch:
  ```
  ets:delete(rpz_hotcache_table,{SRC,UType}),   % old data deleted
  IOC1 = get_ioc(...),                          % [] on failure
  ets:insert(rpz_hotcache_table, {{SRC,UType}, CTime, term_to_binary([])})  % caches []
  ```
  i.e. it does **not** keep stale data forever — it drops the source's contribution and
  caches the empty result.

### The real issues

1. **Stale-forever vs. drop is a genuine tradeoff, not a bug.**
   - Retain old data forever → a permanently dead feed keeps injecting stale/wrong
     indicators into the RPZ indefinitely.
   - Drop on failure (current) → coverage silently disappears on a transient outage that
     outlasted the 3 retries.
   Neither is universally correct; the operator needs to choose per source.

2. **No last-known-good store.** The hot cache is the *only* store of parsed per-source
   IOCs. Once an entry expires and the refetch fails, it's deleted and unrecoverable
   until the feed returns. There is no persistent last-good copy to fall back on.

3. **No source attribution in the merged RPZ.** Sources are flattened with `IOC1 ++ IOC`
   then deduped/whitelisted. The served zone is a union with no record of which indicator
   came from which source, so graceful per-source degradation ("keep A's last-good set,
   drop B's") can't be reconstructed from the zone once built. Per-source data only exists
   while each `{SRC,UType}` cache entry is alive.

### Proposed direction (decide policy before implementing)

- [ ] Distinguish failure types in `get_ioc/2`: non-200 → `{error,{http_status,Code}}`;
      log distinct reasons for `{failed_connect,_}`, `socket_closed_remotely`, `timeout`.
- [ ] Fix the retry asymmetry: retry non-200 statuses (at least 5xx) like connection errors.
- [ ] Have `get_ioc/3` treat a failed download as failure (not empty success) — return a
      sentinel distinct from a genuinely empty feed so the zone-update logic can decide.
- [ ] On failure of an **expired** source, stop the `delete + cache []` behavior. Instead,
      apply a per-source degradation policy:
        - `ignore_unreachable` — keep serving last-good cached data past TTL,
        - up to a configurable **grace / max-staleness window**,
        - with a **hard max-staleness bound** so a permanently dead feed eventually ages
          out (addresses issue 1) instead of lingering forever,
        - or `drop` (current behavior) as an explicit opt-in.
      (See existing TODO: "RPZ behavior: ignore unreachable sources, use old data for
      unreachable sources, do not update the zone".)
- [ ] Add a persistent last-known-good copy per source so data survives cache expiry +
      fetch failure (issue 2).
- [ ] Surface per-source health: last successful fetch time, last error, stale flag —
      via logs and REST stats — so a degraded source is visible instead of silently 0.
- [ ] Tie in with existing TODO items: "Monitor significant drop in # of IoCs and ...
      postpone an update", and "Handle RPZ update if one of a sources is not available or
      a recent update returned significantly low number of indicators".

### Original spec subtasks (for reference)

- 24.1 `get_ioc/2` non-200 → `{error,{http_status,Code}}` instead of `{ok,<<>>}`.
- 24.2 `get_ioc/2` error clause: distinguish `{failed_connect,_}` / `socket_closed_remotely`
       / `timeout` / other in the log.
- 24.3 `get_ioc/3` handle `{error,{http_status,Code}}`: log status, return `[]`.
- 24.4 Docs (`deployment.md` Common Log Messages): non-200 now returns the typed error;
       add specific connection-error entries.
- 24.5 Testing: source returning 403/500 → typed error in logs (not "success" 0 bytes);
       source whose server closes the connection → "connection closed by remote server".
