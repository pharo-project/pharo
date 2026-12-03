"
I am the announcer of Renraku, the code critic framework: I announce what happens to critiques, so that tools can react to it without depending on whoever produced the change. The events I announce are the subclasses of `ReCritiqueEvent`:
- `ReEntityCriticized`, when the critiques of an entity have been computed (`notifyEntity:criticizedWith:`);
- `ReCritiqueBanned`, when the rule of a critique is banned for an entity (`notifyCritique:of:bannedOn:`);
- `ReCritiqueDescriptionViewed`, when the user opens the description of a critique (`notifyCritique:descriptionViewedFor:`).

## Examples

```
ReSystemAnnouncer instanceUnique
```

Listeners subscribe on the unique instance, preferably weakly so that they can be garbage collected, e.g. `ReSystemAnnouncer uniqueInstance weak when: ReCritiqueBanned send: #critiqueBanned: to: aListener`.

## Design Rationale

- I am a separate announcer rather than the system announcer: critique events are frequent (each critique computation announces one) and only interest critique tools.
- Producers do not build events: they send a `notify…` message and I create the event, so that the event classes stay an implementation detail of mine.

## Usage

Who uses me:
1. Producers send me the `notify…` messages: `ReCriticEngine` (`critiquesOf:`, `nodeCritiquesOf:`), the `ban:` methods (`ClassDescription>>#ban:`, `CompiledMethod>>#ban:`, `Package>>#ban:`, `ReImageRuleBaner class>>#ban:`), and `ReAbstractCritique>>#actions` and `StSingleCritiqueResultListPresenter>>#rationaleOfRule` when a description is viewed.
2. Listeners subscribe on `uniqueInstance`: `ReRuleManager class>>#subscribe` drops the rule manager of a package when a rule is banned on that package, so that it is rebuilt with the new bans, and unsubscribes in `unsubscribe`.

There is one instance for the image (`uniqueInstance`). Announcements are delivered in the process of the producer.
"
Class {
	#name : 'ReSystemAnnouncer',
	#superclass : 'Announcer',
	#classInstVars : [
		'uniqueInstance'
	],
	#category : 'Renraku-Announcements',
	#package : 'Renraku',
	#tag : 'Announcements'
}

{ #category : 'instances' }
ReSystemAnnouncer class >> instanceUnique [
	"The announcer shared by the whole image, on which Renraku announces its events."

	<sampleInstance>
	^ self uniqueInstance
]

{ #category : 'instance creation' }
ReSystemAnnouncer class >> uniqueInstance [
	"I'm a singleton…"

	^ uniqueInstance ifNil: [ uniqueInstance := self new ]
]

{ #category : 'announce' }
ReSystemAnnouncer >> notifyCritique: aCritique descriptionViewedFor: anEntity [

	self announce: (
		ReCritiqueDescriptionViewed new
			critique: aCritique;
			entity: anEntity;
			yourself)
]

{ #category : 'announce' }
ReSystemAnnouncer >> notifyCritique: aCritique of: anEntity bannedOn: anEntityBanLevel [

	self announce: (
		ReCritiqueBanned new
			critique: aCritique;
			entity: anEntity;
			entityBanLevel: anEntityBanLevel;
			yourself)
]

{ #category : 'announce' }
ReSystemAnnouncer >> notifyEntity: anEntity criticizedWith: critiques [

	self announce: (
		ReEntityCriticized new
			critiques: critiques;
			entity: anEntity;
			yourself)
]
