"
I am the root of the announcements that Renraku, the code critic framework, emits about the critiques of a code entity (a method, a class, a package...). I only hold the criticized entity (`entity`); my subclasses add the critiques themselves.

`ReSystemAnnouncer uniqueInstance` announces my instances, so that tools can react to what happens to critiques without knowing who produced them.

## Examples

```
ReCritiqueEvent instanceOnObjectClass
```

## Design Rationale

- I am an `Announcement`, so producers (the critic engine, the ban methods, the critique browsers) and listeners stay decoupled: they only share `ReSystemAnnouncer`.
- The hierarchy is split in two on what an event carries: `ReSingleCritiqueEvent` for one critique (`critique`), `ReMultipleCritiquesEvent` for a collection (`critiques`). The concrete leaves only name what happened.

## Usage

Who creates my instances and who uses them:
1. `ReSystemAnnouncer` creates them in its `notify…` methods and announces them:
	- `ReSystemAnnouncer>>#notifyEntity:criticizedWith:` creates a `ReEntityCriticized`; `ReCriticEngine>>#critiquesOf:` and `ReCriticEngine>>#nodeCritiquesOf:` call it each time they compute the critiques of an entity.
	- `ReSystemAnnouncer>>#notifyCritique:of:bannedOn:` creates a `ReCritiqueBanned`; the `ban:` methods (`ClassDescription>>#ban:`, `CompiledMethod>>#ban:`, `Package>>#ban:`, `ReImageRuleBaner class>>#ban:`) call it.
	- `ReSystemAnnouncer>>#notifyCritique:descriptionViewedFor:` creates a `ReCritiqueDescriptionViewed`; `ReAbstractCritique>>#actions` and `StSingleCritiqueResultListPresenter>>#rationaleOfRule` call it when the user opens the description of a critique.
2. Listeners subscribe on `ReSystemAnnouncer uniqueInstance`, e.g. `ReRuleManager class>>#subscribe` reacts to `ReCritiqueBanned` to reset its cached rules.
3. An event is created for a single announcement and then dropped. It is filled once by its creator and only read afterwards.

`ReCritiqueAutofixed` is currently not announced by anybody in the image.
"
Class {
	#name : 'ReCritiqueEvent',
	#superclass : 'Announcement',
	#instVars : [
		'entity'
	],
	#category : 'Renraku-Announcements',
	#package : 'Renraku',
	#tag : 'Announcements'
}

{ #category : 'instances' }
ReCritiqueEvent class >> instanceOnObjectClass [
	"An event about the class Object, without any critique attached."

	<sampleInstance>
	^ self new
		  entity: Object;
		  yourself
]

{ #category : 'accessing' }
ReCritiqueEvent >> entity [
	^ entity
]

{ #category : 'accessing' }
ReCritiqueEvent >> entity: anObject [

	entity := anObject
]
