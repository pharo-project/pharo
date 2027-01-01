"
I hold the announcements that the system sends when its code changes: when a class, a method, a protocol, a package or a package tag is added, modified, renamed or removed. I also announce the evaluated expressions.

## Entry points

- `SystemAnnouncer uniqueInstance` is the announcer to subscribe to. In a class or an instance, `self class codeChangeAnnouncer` answers the one of its environment.
- `SystemAnnouncement` is the root of the announcements. Subscribe to an abstract one, such as `ClassAnnouncement` or `MethodAnnouncement`, to receive all those of a kind.
- `AnnouncementLogger` writes the announcements in the Transcript, for debugging.

## Interactions with other packages

*Depends on*: `Announcements-Core`.

*Used by*: `Kernel-CodeModel`, which sends most of the announcements, and the tools that follow the code: `Epicea` records it, and Calypso and Iceberg refresh themselves.
"
Class {
	#name : 'ManifestSystemAnnouncements',
	#superclass : 'PackageManifest',
	#category : 'System-Announcements-Manifest',
	#package : 'System-Announcements',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemAnnouncements class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
