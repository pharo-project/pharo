"
I know the version of Pharo that runs.

## Entry points

`SystemVersion current` answers the version, with its major and minor numbers and its commit.

## Interactions with other packages

*Depends on*: `Clap-Core`, for the command that prints the version.

*Used by*: `Metacello-Core`, to choose what a baseline loads, and `System-Settings-Core` and `StartupPreferences`, to find the files of this version.
"
Class {
	#name : 'ManifestSystemVersion',
	#superclass : 'PackageManifest',
	#category : 'System-Version-Manifest',
	#package : 'System-Version',
	#tag : 'Manifest'
}
