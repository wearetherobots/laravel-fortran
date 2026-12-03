# Laravel for FORTRAN

**The FORTRAN framework for numerically ambitious applications.**

```fortran
call route_get('/papers/{id}', paper_show, 'papers.show')
call route_get('/benchmark', benchmark_run, 'benchmark', declares='n')
```

![The welcome page, rendered by a FORTRAN process](docs/welcome.png)

> Unofficial, satirical, and fully compiled. Not affiliated with, endorsed by, or sponsored by
> Laravel or Laravel Holdings Inc. "Laravel" is their trademark; we just admire it from 1957.

PHP got Laravel. Go got one. Rust got a dozen. COBOL got
[one](https://github.com/pihedy/laravel-cobol). Science was left behind. Not anymore.

This is a joke that actually works: real routing, real middleware, real templates, a real ORM,
real tests, real CI, one FORTRAN process per HTTP request.

## Features

| Laravel | Laravel for FORTRAN | Status |
|---|---|---|
| Routing | Routes are **procedure pointers** (FORTRAN has had them since 2003; nobody told you), with `{param}` capture, 404 and 405 | Shipped |
| Middleware | `IMPLICIT-NONE`, `VERIFY-CSRF-TOKEN`, `PUNCH-CARD-HEADERS` | Shipped |
| Blade | **Punch templates**: `{{ }}`, `{!! !!}`, `@csrf`, `@include`, and **FORTRAN edit descriptors** | Shipped |
| Eloquent | **Eloquent 77**: fixed-width records, primary keys from 1, truncation as a feature | Shipped |
| Artisan | **fortisan**: `serve`, `migrate`, `make:controller`, `route:list`, `test`, `inspire` | Shipped |
| Octane | One process per request. Octane is a state of mind | Won't fix |

### `IMPLICIT NONE` middleware

Every route declares its inputs. Anything else is rejected **before your controller runs**:

```
GET /papers?utm_source=reddit

422 IMPLICIT NONE
Symbol 'utm_source' at (1) has no IMPLICIT type. Declare it on the route or stop sending it.
```

Strict input allow-listing, with error messages your compiler already taught you to love.

![IMPLICIT NONE rejecting utm_source](docs/implicit-none.png)

### Punch templates speak edit descriptors

```html
<td>{{ id | I3.3 }}</td>            <!-- 007 -->
<td>{{ pi | F8.3 }}</td>            <!-- 3.142 -->
<td>{{ age | ES9.2 }}</td>          <!-- 6.90E+01 -->
<td>{{ year | Z0 }}</td>            <!-- 7A5 -->
```

Any `F`, `E`, `ES`, `EN`, `G`, `I`, `B`, `O` or `Z` descriptor works. Output is escaped unless you
use `{!! !!}`. Your Blade templates cannot print in hexadecimal. Ours can, and nobody asked.

### Eloquent 77

```fortran
m = model('papers', [column('title', 96), column('author', 48), column('year', 4)])
id = papers%create(attrs)          ! first id is 1, as Backus intended
found = papers%find(3, row)        ! byte offset (3-1)*RECL+1, no index needed
```

Every table is a file of fixed-width records. The schema *is* the column widths. Strings longer
than their column are truncated, as nature intended. ACID: atomicity not guaranteed; consistency
of record length guaranteed.

### Benchmarks, in the only unit that matters

```
GET /benchmark?n=512
{"framework":"Laravel for FORTRAN","operation":"matmul","n":512,"seconds":0.007499,"gflops":35.796,...}
```

Every request multiplies two N×N matrices and reports GFLOPS. Measured on a 2 vCPU cloud VM,
`ab -n 2000 -c 16`, lighttpd + CGI, one fresh process per request:

| Route | Requests/s | p50 | p99 |
|---|---|---|---|
| `GET /` (layout + view + CSRF cookie) | 986 | 15 ms | 32 ms |
| `GET /api/papers` (JSON from Eloquent 77) | 1,407 | 11 ms | 22 ms |
| `GET /benchmark?n=128` (a matmul per request) | 945 | 15 ms | 35 ms |

Your numbers will vary. Ours will not, because they are written down in FORTRAN.

## Quickstart

```sh
# needs gfortran 13+ and lighttpd (apt install gfortran lighttpd)
make
./fortisan migrate --seed
./fortisan serve            # http://127.0.0.1:8000
```

Or with Docker:

```sh
docker build -t laravel-fortran .
docker run --rm -p 8000:8000 laravel-fortran
```

```
$ ./fortisan route:list
METHOD  URI                      NAME               IMPLICIT NONE (declared inputs)
-------------------------------------------------------------------------------
GET     /                        home
GET     /papers                  papers.index
POST    /papers                  papers.store       title,author,year
GET     /papers/{id}             papers.show
GET     /api/papers              api.papers.index
GET     /benchmark               benchmark          n
```

## Layout

```
app/Http/Controllers/   controllers (one module each)
app/Models/             models: a table name and column widths
framework/              str, http, view, routing, middleware, orm, kernel
routes/web.f90          routes and the middleware stack
resources/views/        *.punch.html
database/               migrate.f90 (migrations and seeders) and *.dat tables
public/index.f90        front controller, compiled to public/index.cgi
tests/                  unit tests (FORTRAN) and end-to-end tests (CGI)
```

## Tests

```sh
./fortisan test
```

32 unit tests (router, templates, ORM, kernel) and 17 end-to-end tests that drive
`public/index.cgi` exactly as a CGI server would. CI builds with `-Wall` and treats any compiler
warning as a failure.

## How this repo is built

v0.1 was bootstrapped in a single session by Claude (Anthropic), directed by
[WATR](https://github.com/wearetherobots). Every change after that is meant to come through
**watr factory**, our software factory: a tracker issue goes in, a coding agent builds it in an
isolated worktree, and a deterministic gate (build, `-Wall` silence, unit, end-to-end, secrets)
decides. A model can add reds; only the gate can say green. The contract is
[`factory.yaml`](factory.yaml), and factory PRs carry their gate receipt.

## Roadmap

- [ ] `@foreach`, implemented as a `DO` loop with a label
- [ ] Sessions in `COMMON` blocks
- [ ] Eloquent relationships via `EQUIVALENCE`
- [ ] Horizontal scaling with coarrays (`[*]` images instead of pods)
- [ ] Queues as batch jobs, with a JCL driver
- [ ] MPI-wire: Livewire over MPI
- [ ] Fixed-form mode: routes must start in column 7
- [ ] `fortisan tinker`

## FAQ

**Is this production ready?** It compiles, it is tested, and it returns 422 on tracking
parameters. Production has accepted worse.

**Why not Fortran 2023?** Distros ship gfortran 13. We are numerically ambitious, not reckless.

**Why does the ORM truncate my title?** Because you declared it `A96`. Next time, declare it bigger.

## License

MIT. Copyright (c) 2026 WATR Inc. Real programmers can write FORTRAN in any framework.
