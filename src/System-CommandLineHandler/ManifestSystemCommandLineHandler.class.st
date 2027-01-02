"
I handle the arguments given to the image on the command line, and I write to the terminal.

## Entry points

- `CommandLineArguments` holds the arguments.
- `BasicPharoOptionsHandler` handles the general options, such as `--help` and `--list`, then gives the control to the handler of the subcommand.
- `Exit` quits the image without saving, with an exit status.
- `VTermOutputDriver` writes to the terminal, with colors and moves of the cursor.

## Interactions with other packages

*Used by*: `Clap-Core`, which describes a command by its parameters. Prefer it to write a new command.

## Extension points

Subclass `CommandLineHandler` to add a subcommand by hand.

## Platform and loading

I am loaded by the bootstrap, so that the first image can evaluate code and load the rest of Pharo from the command line.
"
Class {
	#name : 'ManifestSystemCommandLineHandler',
	#superclass : 'PackageManifest',
	#category : 'System-CommandLineHandler-Manifest',
	#package : 'System-CommandLineHandler',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemCommandLineHandler class >> manuallyResolvedDependencies [
	^ #( #'Collections-Abstract' #'System-Support' #'Kernel-CodeModel' #'Collections-Streams')
]
