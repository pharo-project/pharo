"
I describe the platforms that Pharo runs on: macOS, Linux and Windows. I also hold the keys of a keyboard, which the platforms encode differently.

## Entry points

- `OSPlatform current` answers the platform of the running image.
- `KeyboardKey` represents a key, independently of the character that it writes.

## Interactions with other packages

*Used by*: `UnifiedFFI`, `FileSystem-Disk`, `OSWindow-SDL2`, `Keymapping-KeyCombinations` and all the code that depends on the platform.

## Extension points

To write code that depends on the platform, subclass `OSPlatformVisitor` instead of testing the class of the platform.
A new platform is a subclass of `OSPlatform` that answers `isActivePlatform`.

## Platform and loading

I am loaded by the bootstrap, without `UnifiedFFI`. What needs it is elsewhere, such as the environment variables, in `System-OSEnvironments`.
"
Class {
	#name : 'ManifestSystemPlatforms',
	#superclass : 'PackageManifest',
	#category : 'System-Platforms-Manifest',
	#package : 'System-Platforms',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemPlatforms class >> manuallyResolvedDependencies [
	^ #( #'Collections-Abstract')
]
