"
I hold a debugger for the terminal, to use when the image runs without a window.
`ClapDbgRunner` defines the command `debug`, which debugs the expression given as argument:

```
pharo --headless Pharo.image debug 1+2
```

## Interactions with other packages

*Depends on*: `Debugger-Model`, for the debug session, and `Clap-Core`, for the command line.

## Extension points

`ClapDbgCommand` is subclassed to add a command to the debugger.
"
Class {
	#name : 'ManifestDebuggerCLI',
	#superclass : 'PackageManifest',
	#category : 'Debugger-CLI-Manifest',
	#package : 'Debugger-CLI',
	#tag : 'Manifest'
}
