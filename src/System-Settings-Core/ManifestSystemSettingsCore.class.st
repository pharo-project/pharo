"
I hold the settings of the system: what a user can configure, and the file that keeps the choices between two images.

## Entry points

`SettingsManager forSystemSettings` builds the settings, and stores or loads their values.

## Interactions with other packages

*Depends on*: `PragmaCollector` to find the declarations, and `STON-Core` to write the file.

*Used by*: `NewTools-SettingsBrowser`, which shows the settings, and `StartupPreferences`, which loads them when an image starts.

## Extension points

- To declare settings, write a class method with the pragma `<systemsettings>`. Its argument is a `SettingsBuilder`.
- A value that STON cannot write by itself, such as a font, needs a subclass of `AbstractStoredSetting`.
"
Class {
	#name : 'ManifestSystemSettingsCore',
	#superclass : 'PackageManifest',
	#category : 'System-Settings-Core-Manifest',
	#package : 'System-Settings-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemSettingsCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization')
]
