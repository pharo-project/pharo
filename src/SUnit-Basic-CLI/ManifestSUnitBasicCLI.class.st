"
I hold the command `test`, which runs the tests of some packages from a terminal, and their report in the XML format of JUnit.

```
pharo Pharo.image test --junit-xml-output 'Kernel-Tests'
```

`ClapTestRunner` is the command, and `HDTestReport` writes the report.

## Interactions with other packages

*Depends on*: `Clap-Core`, for the command line, and `SUnit-Core`.

*Used by*: `SUnit-UI`, which prints the results in the terminal. I load without it, but then only the option `--junit-xml-output` works.

## Extension points

`HDReport` is subclassed to write another report, as `HDCoverageReport` of `SUnit-UI` does.
"
Class {
	#name : 'ManifestSUnitBasicCLI',
	#superclass : 'PackageManifest',
	#category : 'SUnit-Basic-CLI-Manifest',
	#package : 'SUnit-Basic-CLI',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSUnitBasicCLI class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
