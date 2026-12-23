# Object and Executable Format

Raskell has its own binary object format (`.ro`) and executable image
(`.exe`), produced and consumed by `Linker.Linker` using the `binary` package.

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

## `.exe` images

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

## Producing and linking

```bash
raskell build app.rhs        # writes app.ro
raskell build lib.rhs        # writes lib.ro
raskell --link app.ro lib.ro # writes app.exe
raskell app.exe             # runs the linked image
```

The current image format packs the program payload into data sections; the VM
executes the linked program. Native code emission is a future target.

## Limitations (alpha)

- Relocation application is a stub: offsets are recorded but patching is not
  yet performed.
- `.exe` images run through the Raskell VM rather than the OS loader.
