"
I add events to any object: `Object>>#when:send:to:` registers an action for an event, and `Object>>#triggerEvent:` runs the actions.
`EventManager` keeps the actions, and does not prevent the receivers from being garbage collected.
For new code, prefer the announcements of `Announcements-Core`, whose events are objects.
"
Class {
	#name : 'ManifestSystemObjectEvents',
	#superclass : 'PackageManifest',
	#category : 'System-Object Events-Manifest',
	#package : 'System-Object Events',
	#tag : 'Manifest'
}

{ #category : 'testing' }
ManifestSystemObjectEvents class >> deprecatedIn [

	^ #Pharo15
]

{ #category : 'testing' }
ManifestSystemObjectEvents class >> isDeprecated [
	"Symbol-keyed object events. Use announcements instead"

	^ true
]

{ #category : 'meta-data - dependency analyser' }
ManifestSystemObjectEvents class >> manuallyResolvedDependencies [
	^ #(#'Collections-Abstract')
]
