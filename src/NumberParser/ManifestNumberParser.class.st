"
I read numbers from a string or a stream, in the syntax of Pharo: integers in any base, floats, fractions and scaled decimals.

```smalltalk
NumberParser parse: '16r1F'
```

I also add `readFrom:` to the class side of `Number`, `Integer` and `Fraction`.

## Interactions with other packages

*Used by*: `AST-Core`, to read the numbers of the source code, and `FileSystem-Core`.
"
Class {
	#name : 'ManifestNumberParser',
	#superclass : 'PackageManifest',
	#category : 'NumberParser-Manifest',
	#package : 'NumberParser',
	#tag : 'Manifest'
}
