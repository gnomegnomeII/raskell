# Object and Executable Format

Raskell has its own binary object format (`.ro`) and executable image
(`.exe`), produced and consumed by `Linker.Linker` using the `binary` package.

`.exe` files are NOT operating-system binaries. They are Raskell container
images executed by the Raskell loader (`readExecutable` / `runProgramWithArgs`),
not by the OS loader.

## `.ro` objects

An object is a serialized `RFile`:

```
RFile
  rMagic        : RMagic       -- 0x52415748 ("RAWH") plus format words
  rVersion      : Word32       -- currently 1
  rCodeSections : [CodeSection]
  rDataSections : [DataSection]
  rSymbols      : [Symbol]
  rRelocations  : [Relocation]
  rEntryPoint   : Maybe String
```

`CodeSection` carries a name, offset, size, code bytes and an instruction
count. `DataSection` carries a name, offset, size and payload bytes.

A `Symbol` records name, kind (`STFunc`, `STData`, `STGlobal`, `STBuiltin`,
`STExternal`), owning section, offset, size and visibility (`SVGlobal`,
`SVLocal`, `SVWeak`).

A `Relocation` records section index, offset, kind (`R_ABS64`, `R_PC32`,
`R_REL32`), target symbol and addend.

`.ro` objects are always plaintext; encryption applies only to `.exe`
containers.

## Linking

Linking merges all input objects, deduplicates symbols (duplicate definitions
are a link error), applies relocations and writes an `Executable`:

```
Executable
  exeMagic       : Word64      -- 0x4558455241574800 ("EXERAW H")
  exeVersion     : Word32
  exeEntry       : String      -- entry symbol, default "main"
  exeCode        : ByteString  -- concatenated code sections
  exeData        : ByteString  -- concatenated data sections
  exeSymbols     : [Symbol]    -- stripped with --strip
  exeRelocations : [Relocation]
  exeDebugInfo   : ByteString  -- section map for debugging
```

The `Executable` value itself is identical in both container variants below;
only the on-disk wrapping differs.

## `.exe` containers

Two on-disk container variants exist. The loader picks the variant by the
first 8 bytes of the file.

### 1. Legacy plaintext container (format version 1, unmarked)

The original format: a `binary`-serialized `Executable` written directly to
the file. It begins with the `Word64` magic `0x4558455241574800` serialized
by the `binary` package in big-endian order, i.e. the first eight bytes are
`45 58 45 52 41 57 48 00` ("EXERAWH" + NUL).

```
offset  size  field
0       8     exeMagic (Word64, binary-package order: 45 58 45 52 41 57 48 00)
8       4     exeVersion
12      ...   binary serialization of exeEntry, exeCode, exeData,
              exeSymbols, exeRelocations, exeDebugInfo
```

Plaintext containers carry no integrity tag and are never encrypted. They are
still accepted by `readExecutable` for backward compatibility, and are still
produced with `--link --no-encrypt`.

### 2. Encrypted container (magic `RASKENC1`)

New containers wrap the same `binary`-serialized `Executable` in an
authenticated-encryption envelope: the serialization is encrypted with
ChaCha20 (RFC 8439) and covered by a SHA-256 integrity tag. The payload is
encrypted at rest; the Raskell loader decrypts it transparently.

Header layout (84 bytes, all integers little-endian):

```
offset  size  field
0       8     magic: ASCII "RASKENC1"
8       4     format version (Word32LE), currently 1
12      1     encryption flag, must be 1
13      1     cipher id: 1 = ChaCha20 (20 rounds, RFC 8439)
14      1     key source: 0 = default derivation, 1 = user key
15      1     reserved, 0
16      16    salt (KDF salt and entropy source, random per link)
32      12    ChaCha20 nonce (random per link)
44      8     payload ciphertext length in bytes (Word64LE)
52      32    integrity tag (SHA-256 digest, see below)
84      N     ciphertext (N = payload length)
```

The file must be exactly `84 + payload length` bytes; a size mismatch is a
load error.

#### Key derivation (KDF)

The 32-byte ChaCha20 key is derived as:

```
key = SHA-256("raskell-linker-v1" ++ user_key_bytes ++ salt)
```

- `"raskell-linker-v1"` is a fixed project constant (ASCII).
- `user_key_bytes` are the ASCII bytes of the `--key` value, or empty when
  the executable was linked without `--key` (key source 0).
- `salt` is the 16-byte header salt.

Because the derivation is deterministic, a default-derivation executable can
always be decrypted by the loader without any secret material: this provides
obfuscation and tamper evidence, not secrecy. A `--key` executable adds real
secrecy: the loader must recover the same user key at run time (see below).

#### Cipher

ChaCha20 exactly per RFC 8439: 256-bit key, 96-bit nonce, 20 rounds
(10 double rounds), little-endian word encoding. The block counter starts at
0 and increments once per 64-byte block. Encryption and decryption are the
same XOR operation against the keystream.

#### Integrity tag

```
tag = SHA-256(salt ++ ciphertext ++ nonce)
```

The tag is stored at header offset 52. `readExecutable` recomputes it and
fails with a clear error (non-zero exit) on mismatch: any modification of the
salt, ciphertext or nonce is detected. The tag is unkeyed, so it detects
accidental corruption and casual tampering but is not an authenticity proof
against an attacker who can recompute the tag.

#### User keys and `RASK_EXE_KEY`

When an executable is linked with `--key <k>`, the header key source is 1 and
the loader requires the same key at run time via the environment variable
`RASK_EXE_KEY`:

```bash
raskell --link --key secret app.ro   # links app.exe with user key
RASK_EXE_KEY=secret raskell app.exe  # runs it
raskell app.exe                      # fails: key required
```

Executables linked without `--key` never consult `RASK_EXE_KEY`; a stale
value in the environment is ignored for them.

## Producing and linking

```bash
raskell build app.rhs                  # writes app.ro
raskell build lib.rhs                  # writes lib.ro
raskell --link app.ro lib.ro           # writes app.exe (encrypted by default)
raskell --link --key <k> app.ro        # writes app.exe encrypted with user key <k>
raskell --link --no-encrypt app.ro     # writes legacy plaintext app.exe
raskell app.exe                        # runs the linked image (decrypts transparently)
```

`--link` option parsing: `--key <k>` and `--no-encrypt` are stripped from the
argument list before the remaining `.ro` files are collected. `--key` without
a value is an error. When both are given, `--no-encrypt` wins and `--key` is
ignored (plaintext output).

The loader API (`Linker.Linker`) exposes the same behavior:

- `readExecutable :: FilePath -> IO (Either String Executable)` accepts both
  container variants; for `RASKENC1` files it reads `RASK_EXE_KEY` from the
  environment when the header key source is 1.
- `readExecutableWithKey :: Maybe String -> FilePath -> IO (Either String Executable)`
  is the same, with an explicit user key instead of the environment.
- `writeExecutableWith :: FilePath -> Executable -> LinkOptions -> IO ()`
  writes either variant; `LinkOptions { loEncrypt :: Bool, loUserKey :: Maybe String }`
  with `defaultLinkOptions = LinkOptions True Nothing` (encrypted, no user key).
- `linkWith :: LinkConfig -> LinkOptions -> IO ()` links and writes with
  options; `link` remains the default (encrypted) entry point.

Legacy files (first bytes `45 58 45 52 ...`, no `RASKENC1` magic) are decoded exactly as
before; no key material is consulted.

## Security notes

- Default-derivation encryption is obfuscation plus tamper evidence: the key
  is derivable from public constants plus the on-file salt, so it stops
  casual inspection (`strings` finds no payload literals) and detects
  corruption, but does not protect against a determined reader.
- `--key` adds secrecy: without `RASK_EXE_KEY` matching the link-time key,
  the payload cannot be recovered. The key is supplied through the
  environment, not command-line arguments.
- The integrity tag fails loudly (load error, non-zero exit) on any detected
  modification; the loader never executes unverified payload bytes.

## Limitations

- Relocation application is a stub: offsets are recorded but patching is not
  yet performed.
- `.exe` images run through the Raskell VM rather than the OS loader.
- The KDF is a single SHA-256 pass (no iterated hashing); this is intentional
  for the obfuscation/tamper-evidence threat model above.