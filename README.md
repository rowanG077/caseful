# caseful

`caseful` is a tiny Haskell CLI that enforces consistent identifier
casing across Haskell namespaces:

- modules, types, classes, data constructors: `UpperCamelCase`
- value binders, record fields, type variables: `lowerCamelCase`
- acronyms are normalized as words, so `UUID` becomes `Uuid`

## Usage

Check one file:

```bash
cabal run caseful -- src/Foo.hs
```

Check a directory recursively:

```bash
cabal run caseful -- src test
```

The tool exits with code `1` when it finds violations or parse errors, which
makes it easy to wire into CI or an editor command.

