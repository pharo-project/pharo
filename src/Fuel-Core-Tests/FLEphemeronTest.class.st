Class {
	#name : 'FLEphemeronTest',
	#superclass : 'FLSerializationTest',
	#category : 'Fuel-Core-Tests-Base',
	#package : 'Fuel-Core-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
FLEphemeronTest >> testEphemeronSupport [
	| unsupported |
	unsupported := { FinalizationRegistryEntry }.
	Object allSubclasses
		select: [ :class |
			class classLayout class == EphemeronLayout and: [
				(unsupported includes: class) not ] ]
		thenDo: [ :class |
			self assert: (class includesSelector: #fuelCheckEphemeronSupport) ]
]

{ #category : 'tests' }
FLEphemeronTest >> testSupportForFinalizationRegistryEntry [
	| ephemeron |
	ephemeron := FinalizationRegistryEntry new.
	self
		should: [ ephemeron fuelCheckEphemeronSupport ]
		raise: FLNotSerializable
		whoseDescriptionIncludes: 'Unsupported ephemeron implementation'
		description: 'FinalizationRegistryEntry serialization is not supported'
]

{ #category : 'tests' }
FLEphemeronTest >> testSupportForWeakKeyAssociation [
	| ephemeron errorString |
	ephemeron := WeakKeyAssociation new.
	errorString := 'Unsupported use of ephemeron'.
	self
		should: [ ephemeron fuelCheckEphemeronSupport ]
		raise: FLNotSerializable
		whoseDescriptionIncludes: errorString
		description: 'WeakKeyAssociation with nil container is not supported'.
	
	ephemeron
		key: 'key'
		value: 'value'.
	self
		should: [ ephemeron fuelCheckEphemeronSupport ]
		raise: FLNotSerializable
		whoseDescriptionIncludes: errorString
		description: 'WeakKeyAssociation with nil container is not supported'.
		
	ephemeron container: Set new.
	self
		should: [ ephemeron fuelCheckEphemeronSupport ]
		raise: FLNotSerializable
		whoseDescriptionIncludes: errorString
		description: 'WeakKeyAssociation is only supported with dictionary containers'.
		
	ephemeron container: Dictionary new.
	self
		shouldnt: [ ephemeron fuelCheckEphemeronSupport ]
		raise: FLNotSerializable.
		
	ephemeron container: WeakKeyDictionary new.
	self
		shouldnt: [ ephemeron fuelCheckEphemeronSupport ]
		raise: FLNotSerializable
]

{ #category : 'tests' }
FLEphemeronTest >> testWeakKeyAssociationMourningBeforeMaterialization [
	"This tests serialization / materialization of WeakKeyAssociation, which is an ephemeron class.
	The key is strongly referenced until the dictionary is serialized, then released. The garbage collector then sends #mourn to the ephemeron, which removes itself from its container. The materialized copy is not finalized because its key is nil.
	Without the strong reference, any garbage collection before the serialization, such as a scavenge triggered by the serializer's allocations, could mourn the ephemeron too early. #testWeakKeyAssociationWithoutStrongReference covers that case."

	| dictionary key ephemeron materializedDictionary |
	dictionary := Dictionary new.
	key := Object new.
	ephemeron := WeakKeyAssociation new
		key: key;
		value: 'value';
		container: dictionary.
	dictionary add: ephemeron.

	self denyEmpty: dictionary.
	
	self serialize: dictionary.
	key := nil.
	Smalltalk garbageCollect.
	self assertEmpty: dictionary.
	
	materializedDictionary := self materialized.
	self denyEmpty: materializedDictionary.
	self assert: materializedDictionary size equals: 1.
	self assert: materializedDictionary associations first key isNil.
	self assert: materializedDictionary associations first value equals: 'value'.
	
	Smalltalk garbageCollect.
	self denyEmpty: materializedDictionary
]

{ #category : 'tests' }
FLEphemeronTest >> testWeakKeyAssociationMourningBeforeSerialization [
	"This tests serialization / materialization of WeakKeyAssociation, which is an ephemeron class.
	When the key is not strongly referenced, which is the case here, the garbage collector
	will send #mourn to the object to finalize it. This will cause the ephemeron to remove itself
	from its container."

	| dictionary ephemeron |
	dictionary := Dictionary new.
	ephemeron := WeakKeyAssociation new
		key: Object new;
		value: 'value';
		container: dictionary.
	dictionary add: ephemeron.

	Smalltalk garbageCollect.
	self assertEmpty: dictionary
]

{ #category : 'tests' }
FLEphemeronTest >> testWeakKeyAssociationWithStrongReference [
	"This tests serialization / materialization of WeakKeyAssociation, which is an ephemeron class.
	When the key is strongly referenced, which is the case here, the garbage collector will
	not finalize the ephemeron."

	| dictionary key ephemeron materializedDictionary |
	dictionary := Dictionary new.
	key := Object new.
	ephemeron := WeakKeyAssociation new
		key: key;
		value: 'value';
		container: dictionary.
	dictionary add: ephemeron.

	self denyEmpty: dictionary.
	
	self serialize: dictionary.
	Smalltalk garbageCollect.
	self denyEmpty: dictionary.
	
	materializedDictionary := self materialized.
	self denyEmpty: materializedDictionary.
	self assert: materializedDictionary size equals: 1.
	self assert: materializedDictionary associations first key isNil.
	self assert: materializedDictionary associations first value equals: 'value'.
	
	Smalltalk garbageCollect.
	self denyEmpty: materializedDictionary
]

{ #category : 'tests' }
FLEphemeronTest >> testWeakKeyAssociationWithStrongReferenceInGraph [
	"This tests serialization / materialization of WeakKeyAssociation, which is an ephemeron class.
	When the key is strongly referenced, which is the case here, the garbage collector will
	not finalize the ephemeron.
	If the ephemeron's key is strongly referenced from inside the graph the key should also
	be serialized."

	| dictionary ephemeron materializedDictionary |
	dictionary := Dictionary new.
	ephemeron := WeakKeyAssociation new
		key: Object new;
		value: 'value';
		container: dictionary.
	dictionary add: ephemeron.

	self denyEmpty: dictionary.
	
	self serialize: {dictionary. ephemeron key}.
	Smalltalk garbageCollect.
	self denyEmpty: dictionary.
	
	materializedDictionary := self materialized first.
	self denyEmpty: materializedDictionary.
	self assert: materializedDictionary size equals: 1.
	self assert: materializedDictionary associations first key class identicalTo: Object.
	self assert: materializedDictionary associations first value equals: 'value'.
	
	Smalltalk garbageCollect.
	"As there's no strong reference to the materialized key, the ephemeron should
	be finalized by the garbage collector and remove itself from its container."
	self assertEmpty: materializedDictionary
]

{ #category : 'tests' }
FLEphemeronTest >> testWeakKeyAssociationWithoutStrongReference [
	"This tests serialization / materialization of WeakKeyAssociation, which is an ephemeron class.
	When the key is not strongly referenced, which is the case here, the garbage collector sends #mourn to the ephemeron, which removes itself from its container. Serializing the container afterwards gives an empty dictionary."

	| dictionary ephemeron materializedDictionary |
	dictionary := Dictionary new.
	ephemeron := WeakKeyAssociation new
		             key: Object new;
		             value: 'value';
		             container: dictionary.
	dictionary add: ephemeron.

	Smalltalk garbageCollect.
	self assertEmpty: dictionary.

	self serialize: dictionary.
	materializedDictionary := self materialized.
	self assertEmpty: materializedDictionary
]
