"
I hold what a user can set at the start of an image: the scripts of the preference folders and the options of the command line.

## Entry points

- `StartupPreferencesLoader` finds the `.st` files of the preference folders and runs them. `StartupPreferencesLoader preferencesGeneralFolder` answers the folder for all the versions of Pharo, and `preferencesVersionFolder` the one of this version.
- `StartupAction` is a piece of code that the loader writes in these files, to run at each start or only once.
- `PharoOptionsHandler` handles the options of the command line, such as `--no-default-preferences` and `--preferences-file`.
- `CommandLinePasswordManager` protects the command line of a deployed image with a password.

## Interactions with other packages

*Depends on*: `System-CommandLineHandler`. `PharoOptionsHandler` replaces its `BasicPharoOptionsHandler`, which knows no preferences.
"
Class {
	#name : 'ManifestStartupPreferences',
	#superclass : 'PackageManifest',
	#category : 'StartupPreferences-Manifest',
	#package : 'StartupPreferences',
	#tag : 'Manifest'
}
