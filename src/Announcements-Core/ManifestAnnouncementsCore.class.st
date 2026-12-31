"
I hold the announcements, the Pharo version of the Observer pattern: an object announces an event, and the objects that subscribed to this kind of event react to it, without the first one knowing them.

## Entry points

- `Announcement` is subclassed to define an event.
- `Announcer` keeps the subscriptions and sends the announcements. Subscribe with `when:send:to:` or `when:do:for:`, and announce with `announce:`.
- `Announcer>>#weak` makes subscriptions that do not keep the subscriber in memory. Use `when:send:to:` with it: a block would hold the subscriber.

An error in a subscriber does not stop the delivery to the others: it is raised in another process.

## Interactions with other packages

*Depends on*: `Kernel` and the `Collections-*` packages of the kernel only.

*Used by*:
- `System-Announcements`, for the events about code changes.
- `SUnit-Core`, `Epicea` and `PragmaCollector`, for their own events.
- `Morphic-Core`, `Morphic-Widgets` and `Spec2-Core`, for the events of the user interface.

*Must not depend on*: any package loaded after the kernel that the bootstrap builds, such as `Traits`. I am part of this kernel.
"
Class {
	#name : 'ManifestAnnouncementsCore',
	#superclass : 'PackageManifest',
	#category : 'Announcements-Core-Manifest',
	#package : 'Announcements-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestAnnouncementsCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Collections-Streams' #'Kernel-CodeModel' #'System-Finalization' #'Collections-Abstract')
]

{ #category : 'code-critics' }
ManifestAnnouncementsCore class >> ruleBadMessageRule2V1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#WeakAnnouncementSubscription #makeStrong #false)) #'2023-07-15T11:58:39.026873+02:00') )
]

{ #category : 'code-critics' }
ManifestAnnouncementsCore class >> ruleUsesAddRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#AnnouncementSetWithExclusions #addExclusion: #false)) #'2023-10-18T00:00:08.665608+02:00') )
]
