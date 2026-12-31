"
I hold Clap, the library that describes the commands of the Pharo command line, parses their arguments and writes their help.

Clap works in three steps:

1. A command is described by a specification: a `ClapCommandSpec`, with its flags (`ClapFlag`), its positional arguments (`ClapPositional`) and its subcommands.
2. When a command is called, a `ClapContext` matches the specification with the arguments that come from the shell.
3. The context gives the result of the match to the command, which runs. It also gives access to the external resources, such as the standard streams, so that a test can replace them.

## Interactions with other packages

*Depends on*: `System-CommandLineHandler`. `ClapCommandLineHandler` is the handler through which the image finds my commands.

*Used by*: the packages that define commands, such as `Clap-Commands-Pharo`, `CodeImport-Commands`, `Metacello-CommandLine`, `SUnit-Basic-CLI` and `Hermes-Extensions`.

## Extension points

To add a command, subclass `ClapPharoApplication`, answer its `ClapCommandSpec` from a class side method with the pragma `<commandline>`, and implement `execute`. The class also gives the common options, such as `addSaveFlagTo:` and `addNoQuitOptionTo:`.
For a command that has nothing to do with the image, subclass `ClapApplication`.
"
Class {
	#name : 'ManifestClapCore',
	#superclass : 'PackageManifest',
	#category : 'Clap-Core-Manifest',
	#package : 'Clap-Core',
	#tag : 'Manifest'
}
