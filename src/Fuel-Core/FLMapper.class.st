"
I map the objects of a graph being serialized by Fuel to the cluster that will store them, and trace their references so that they get mapped too. I am the root of the mappers, which form a chain of responsibility: each mapper either maps the object (`mapAndTrace:`) or passes it to the `next` one.

My subclasses, in the order an analysis chains them:
- `FLPluggableSubstitutionMapper`: one per substitution of the configuration; maps the objects that match its condition to their substitute;
- `FLLightGlobalMapper`: maps the global objects (classes, traits, `Smalltalk` globals) to a reference to the global, instead of serializing them;
- `FLFullGeneralMapper`: serializes fully the behaviors and methods that must travel with the graph (e.g. anonymous classes, or those the configuration asks for);
- `FLLightGeneralMapper`: the last of the chain, maps any other object to its default cluster by double dispatch (`fuelAccept:` sends it a `visit…:` message).

I provide the helpers to find or create the cluster of an object in the clusterization of the analysis: `mapAndTraceByClusterName:to:` (one cluster per cluster class) and `mapAndTraceByObjectClass:to:` (one cluster per object class).

## Examples

```
FLLightGlobalMapper instanceFollowedByGeneralMapper
```

## Design Rationale

- A chain of responsibility keeps each mapping policy small and independent, and makes the policy configurable: substitutions are mappers inserted at the head of the chain, before the standard ones.
- The last mapper handles every object through the `visit…:` double dispatch, so a class can choose its own cluster by overriding `fuelAccept:` without changing any mapper.
- Clusters are kept in buckets of the clusterization (`clusterInstanceOf:keyInBucket:factory:`) and created on the first object that needs them, so a serialization only creates the clusters it uses.

## Usage

Who creates mappers and who uses them:
1. An `FLAnalysis`, created during a serialization, creates its chain in `FLAnalysis>>#initializeMapperChains`: `substitutionMappers` (from the substitutions of the configuration) followed by `standardMappers`, linked with `next:`.
2. The analysis sends `mapAndTrace:` to the first mapper of the chain for every object it traces (`FLAnalysis>>#mapAndTrace:`); objects the serializer itself adds bypass the substitutions (`privateMapAndTrace:`).
3. The mapper adds the object to its cluster and traces the object through the analysis, which pushes its references to be mapped in turn.

Mappers are created for one analysis and dropped with it. They are not shared between serializations nor between processes.

## Invariants and Assumptions

- I must be created inside a Fuel context (`FLConfiguration>>#useDuring:`): `initialize` reads the current analysis (`self context analysis`) and the configuration is read from the current context too.
- Every mapper but the last has a `next`: a mapper that does not map an object must pass it on.
"
Class {
	#name : 'FLMapper',
	#superclass : 'Object',
	#traits : 'TFLConfigurable',
	#classTraits : 'TFLConfigurable classTrait',
	#instVars : [
		'next',
		'analysis'
	],
	#category : 'Fuel-Core-Mappers',
	#package : 'Fuel-Core',
	#tag : 'Mappers'
}

{ #category : 'protected-mapping' }
FLMapper >> clusterInstanceOf: aClusterClass keyInBucket: clusterKey factory: clusterFactory [

	| bucket |
	bucket := aClusterClass clusterBucketIn: analysis clusterization.
	^ bucket
		at: clusterKey
		ifAbsentPut: [ 
			clusterFactory value 
				traceWith: analysis;
				yourself ].
]

{ #category : 'protected-mapping' }
FLMapper >> clusterKeyedByClusterName: aClusterClass [

	^ self
		clusterKeyedByClusterName: aClusterClass 
		factory:  [ aClusterClass newAnalyzing ]
]

{ #category : 'protected-mapping' }
FLMapper >> clusterKeyedByClusterName: aClusterClass factory: clusterFactory [

	^ self
		clusterInstanceOf: aClusterClass
		keyInBucket: aClusterClass name
		factory: clusterFactory
]

{ #category : 'protected-mapping' }
FLMapper >> clusterKeyedByObjectClass: clusterClass class: objectClass [

	^ self 
		clusterInstanceOf: clusterClass 
		keyInBucket: objectClass 
		factory: [ clusterClass newAnalyzing: objectClass ]
]

{ #category : 'initialization' }
FLMapper >> initialize [
	super initialize.
	
	analysis := self context analysis
]

{ #category : 'mapping' }
FLMapper >> mapAndTrace: anObject [

	self subclassResponsibility
]

{ #category : 'protected-mapping' }
FLMapper >> mapAndTraceByClusterName: anObject to: aClusterClass [

	(self clusterKeyedByClusterName: aClusterClass)
		add: anObject traceWith: analysis
]

{ #category : 'protected-mapping' }
FLMapper >> mapAndTraceByObjectClass: anObject to: aClusterClass [

	(self clusterKeyedByObjectClass: aClusterClass class: anObject class)
		add: anObject traceWith: analysis
]

{ #category : 'accessing' }
FLMapper >> next: anObject [
	next := anObject
]

{ #category : 'visiting' }
FLMapper >> visitSubstitution: anObject by: aSubstitute [
	next
		visitSubstitution: anObject
		by: aSubstitute
]
