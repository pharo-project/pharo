"
I format Pharo code: I print a syntax tree as source text, with the line breaks, tabs and spaces chosen in the settings.

## Entry points

```smalltalk
EFFormatter new format: (OCParser parseExpression: '3+4')
```

- `EFFormatter` is the default formatter of the tools. `BuoyFormatter` and `EFMinimalSpaceFormatter` are variants with other conventions.
- `EFContext` holds the settings.
- `reformat`, sent to a compiled method, and `reformatAll`, sent to a class, recompile installed code with the formatter of its package.

## Interactions with other packages

*Depends on*: `AST-Core`, for the syntax tree and the superclass of the formatters.

*Used by*: the tools, through `OCProgramNode class>>#formatterClass`. `BaselineOfIDE` registers me there.
"
Class {
	#name : 'ManifestEnlumineurFormatter',
	#superclass : 'PackageManifest',
	#category : 'EnlumineurFormatter-Manifest',
	#package : 'EnlumineurFormatter',
	#tag : 'Manifest'
}
