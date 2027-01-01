"
I am the load target: I visit the load directives (fetched before) and load them through the engine's loader, atomically or one by one as the directives say, running their pre and post load do-its.

load: is the whole step: the directives, then the BaselineOf classes the resolver read without installing them, from the versions chosen, then the registry: every project of the resolution registered as loaded, with its version and groups.
"
Class {
	#name : 'MetacelloLoadTarget',
	#superclass : 'MetacelloTarget',
	#category : 'Metacello-Core-Targets',
	#package : 'Metacello-Core',
	#tag : 'Targets'
}

{ #category : 'accessing' }
MetacelloLoadTarget >> baselineFor: aDirective [

	^ aDirective spec project baseline
]

{ #category : 'loading' }
MetacelloLoadTarget >> installResolvedBaselines [
	"Once the projects are loaded, install the BaselineOf classes the resolver read without installing, each from the version chosen"

	engine resolution projects do: [ :project |
		project installsBaseline ifTrue: [ engine doLoadProjectSpecFrom: project projectSpec projectPackage ] ]
]

{ #category : 'loading' }
MetacelloLoadTarget >> load: aDirective [
	"Load what aDirective says, install the BaselineOf classes the resolver read without installing, and register every project loaded"

	aDirective acceptVisitor: self.
	self installResolvedBaselines.
	self registerResolvedProjectsAsLoaded
]

{ #category : 'loading' }
MetacelloLoadTarget >> loadPackageDirectives: aCollectionOfDirectives [
	"Load the packages of aCollectionOfDirectives together, without those the image already has (see MetacelloDirective>>beInImage). Say first what loads: when a package fails to compile, the last line printed names it"

	| directives |
	directives := aCollectionOfDirectives reject: [ :each | each isInImage ].
	directives ifEmpty: [ ^ self ].
	MetacelloNotification signal: 'Loading -> ' , ((directives collect: [ :each | each packageName ]) joinUsing: ', ') , ' (' , ((directives collect: [ :each | each spec project label ]) asSet asSortedCollection joinUsing: ', ') , ')'.
	engine loader loadAtomicPackageDirectives: directives engine: engine
]

{ #category : 'accessing' }
MetacelloLoadTarget >> loader [
	
	^ engine loader
]

{ #category : 'loading' }
MetacelloLoadTarget >> registerResolvedProjectsAsLoaded [
	"Every project of the resolution, root or dependency, is in the image: register each as loaded, at the version chosen and with the groups loaded (see MetacelloProjectRegistration>>#isInstalled). The registry is the one of this load (see MetacelloProjectRegistry class>>#copyRegistryDuring:commitIfSuccess:)"

	| registry |
	registry := MetacelloProjectRegistry registry.
	engine resolution projects do: [ :each | registry registerLoaded: each projectSpec ]
]

{ #category : 'visiting' }
MetacelloLoadTarget >> visitAtomicLoadDirective: aMetacelloAtomicLoadDirective [ 
	
	| atomicLoader |
	atomicLoader := MetacelloAtomicLoad new.
	atomicLoader target: self.
	aMetacelloAtomicLoadDirective loadDirectives do: [ :dir |
		dir acceptVisitor: atomicLoader ].
	atomicLoader finishLoading.
]

{ #category : 'visiting' }
MetacelloLoadTarget >> visitLinearLoadDirective: aMetacelloLinearLoadDirective [

	aMetacelloLinearLoadDirective loadDirectives do: [ :dir |
		dir acceptVisitor: self ]
]

{ #category : 'visiting' }
MetacelloLoadTarget >> visitPackageLoadDirective: aMetacelloPackageLoadDirective [

	self loadPackageDirectives: { aMetacelloPackageLoadDirective }
]

{ #category : 'visiting' }
MetacelloLoadTarget >> visitPostLoadDirective: aMetacelloPostLoadDirective [

	aMetacelloPostLoadDirective isInImage ifTrue: [ ^ self ].
	aMetacelloPostLoadDirective spec postLoadDoIt ifNotNil: [ :symbol |
			MetacelloNotification signal: 'Executing: ' , aMetacelloPostLoadDirective label.
			
			MetacelloNotification 
				logTimeDuring: [
						symbol valueWithEnoughArguments: {
								(self baselineFor: aMetacelloPostLoadDirective).
								self.
								aMetacelloPostLoadDirective spec } ] 
				description: 'Done executing: ' , aMetacelloPostLoadDirective label  ]
]

{ #category : 'visiting' }
MetacelloLoadTarget >> visitPreLoadDirective: aMetacelloPreLoadDirective [

	aMetacelloPreLoadDirective isInImage ifTrue: [ ^ self ].
	aMetacelloPreLoadDirective spec preLoadDoIt ifNotNil: [ :symbol |
			MetacelloNotification signal: 'Executing: ' , aMetacelloPreLoadDirective label.

			MetacelloNotification 
				logTimeDuring: [
						symbol valueWithEnoughArguments: {
								(self baselineFor: aMetacelloPreLoadDirective).
								self.
								aMetacelloPreLoadDirective spec } ] 
				description: 'Done executing: ' , aMetacelloPreLoadDirective label  ]
]
