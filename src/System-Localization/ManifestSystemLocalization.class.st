"
I know the languages, the countries and the locale of the user.

## Entry points

- `Locale current` answers the current locale, and `LocaleID` identifies one, such as `en-US`.
- `Locale class>>#localeAnnouncer` announces a `LocaleChanged` when it changes.
- `String>>#translated` translates a text to the current language.

## Interactions with other packages

*Used by*: `Spec2-Core`.

## Extension points

I hold no translations: `NaturalLanguageTranslator` answers the text as it is. `NaturalLanguageTranslator class>>#current:` registers a real translator.
"
Class {
	#name : 'ManifestSystemLocalization',
	#superclass : 'PackageManifest',
	#category : 'System-Localization-Manifest',
	#package : 'System-Localization',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemLocalization class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams' #'System-Platforms' #'Collections-Abstract')
]
