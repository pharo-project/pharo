"
I print the numbers: in another base, with a given number of digits or decimals, with separators, or as sizes for a human reader. I am mostly made of extensions of the numbers.

## Entry points

`FloatPrintPolicy` chooses how the floats are printed: exactly, which is the default, or faster and with less accuracy.

```smalltalk
FloatPrintPolicy value: InexactFloatPrintPolicy new during: [ 0.1 printString ]
```

## Interactions with other packages

I am loaded by the bootstrap. My tests are in `Kernel-Tests`.
To read a number from a text, see `NumberParser`.
"
Class {
	#name : 'ManifestSystemNumberPrinting',
	#superclass : 'PackageManifest',
	#category : 'System-NumberPrinting-Manifest',
	#package : 'System-NumberPrinting',
	#tag : 'Manifest'
}
