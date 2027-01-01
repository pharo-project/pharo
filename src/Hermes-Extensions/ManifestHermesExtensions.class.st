"
I complete `Hermes` once the first image of the bootstrap runs: I choose what to do when a class or a method already exists, and define the command `loadHermes`.

## Entry points

`HermesClapCommand` is the command. Its class comment lists the options. `HEExtendedInstaller` is the installer it uses.

## Interactions with other packages

*Depends on*: `Hermes`, which loads me, and `Clap-Core`, for the command.

## Extension points

`HEDuplicationModeStrategy` is subclassed to add a choice to the option `--on-duplication`. The present ones are `fail`, `ignore` and `replace`.

## Design Rationale

I am apart from `Hermes` because its size counts: each class of the first image makes the bootstrap longer.
"
Class {
	#name : 'ManifestHermesExtensions',
	#superclass : 'PackageManifest',
	#category : 'Hermes-Extensions-Manifest',
	#package : 'Hermes-Extensions',
	#tag : 'Manifest'
}
