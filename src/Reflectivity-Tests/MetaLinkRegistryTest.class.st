Class {
	#name : 'MetaLinkRegistryTest',
	#superclass : 'ReflectivityTestCase',
	#instVars : [
		'registry',
		'permalink'
	],
	#category : 'Reflectivity-Tests-Base',
	#package : 'Reflectivity-Tests',
	#tag : 'Base'
}

{ #category : 'running' }
MetaLinkRegistryTest >> setUp [

	super setUp.

	registry := MetaLinkRegistry new.
	permalink := PermaLink new.
	permalink slotOrVarClass: ReflectivityExamples2.
	permalink slotOrVariable: (ReflectivityExamples2 lookupVar: #instVar2).
	registry registerPermaLink: permalink.
	registry slotSourcesAt: ReflectivityExamples2 ifAbsentPut: [
		Set new
			add: permalink slotOrVariable;
			yourself ]
]

{ #category : 'tests' }
MetaLinkRegistryTest >> testCanReinstallPermaLink [
	"A slot that already has the permalink of another link can take this one. It cannot take the same link twice."

	| link permaLinkOn |
	link := MetaLink new.
	permaLinkOn := [ :slotName |
		               PermaLink new
			               link: link;
			               slotOrVarClass: ReflectivityExamples2;
			               slotOrVariable: (ReflectivityExamples2 slotNamed: slotName);
			               yourself ].
	registry registerPermaLink: (permaLinkOn value: #instVar).
	self assert: (registry canReinstallPermaLink: (permaLinkOn value: #instVar2)).

	registry registerPermaLink: (permaLinkOn value: #instVar2).
	self deny: (registry canReinstallPermaLink: (permaLinkOn value: #instVar2))
]

{ #category : 'tests' }
MetaLinkRegistryTest >> testPermaLinksForMethod [
	|plinks|
	plinks := registry permaLinksForMethod: ReflectivityExamples2Subclass>>#useInstVarInSubclass.
	self assert: plinks size equals: 1.
	self assert: plinks first identicalTo: permalink
]

{ #category : 'tests' }
MetaLinkRegistryTest >> testSlotSourcesConsiderClassesHierarchy [

	| slotSources |
	slotSources := (registry
		                slotSourcesAt: ReflectivityExamples2Subclass
		                ifAbsent: [ nil ]) flattened.
	self assert: slotSources size equals: 1.
	self
		assert: slotSources asArray first
		identicalTo: permalink slotOrVariable
]
