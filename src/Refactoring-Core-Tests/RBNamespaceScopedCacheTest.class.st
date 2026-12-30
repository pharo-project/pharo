"
Regression tests verifying that package-scoped implementor and sender queries on RBNamespace do not poison whole-model or other package-scoped caches.
"
Class {
	#name : 'RBNamespaceScopedCacheTest',
	#superclass : 'TestCase',
	#category : 'Refactoring-Core-Tests-Model',
	#package : 'Refactoring-Core-Tests',
	#tag : 'Model'
}

{ #category : 'tests' }
RBNamespaceScopedCacheTest >> testPackageScopedImplementorsDoNotPoisonWholeModelOrOtherPackages [

	| model pkgA pkgB clsA clsB scopedA scopedB allImpls scopedAfterAll |
	model := RBNamespace onEnvironment: (RBClassEnvironment classes: #(  )).
	pkgA := #'ScopedCacheTestPkgA'.
	pkgB := #'ScopedCacheTestPkgB'.
	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #ScopedCacheClassA;
			package: pkgA ].
	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #ScopedCacheClassB;
			package: pkgB ].
	clsA := model classNamed: #ScopedCacheClassA.
	clsB := model classNamed: #ScopedCacheClassB.
	clsA compile: 'sharedProbeSelector ^ 1' classified: #( #accessing ).
	clsB compile: 'sharedProbeSelector ^ 2' classified: #( #accessing ).

	scopedA := model allImplementorsOf: #sharedProbeSelector inPackages: { pkgA }.
	self assertCollection: scopedA asSet equals: (Set with: clsA).

	scopedB := model allImplementorsOf: #sharedProbeSelector inPackages: { pkgB }.
	self assertCollection: scopedB asSet equals: (Set with: clsB).

	allImpls := model allImplementorsOf: #sharedProbeSelector.
	self assertCollection: allImpls asSet equals: (Set with: clsA with: clsB).

	scopedAfterAll := model allImplementorsOf: #sharedProbeSelector inPackages: { pkgA }.
	self assertCollection: scopedAfterAll asSet equals: (Set with: clsA)
]

{ #category : 'tests' }
RBNamespaceScopedCacheTest >> testPackageScopedReferencesDoNotPoisonWholeModelOrOtherPackages [

	| model pkgA pkgB clsA clsB scopedA scopedB allRefs scopedAfterAll |
	model := RBNamespace onEnvironment: (RBClassEnvironment classes: #(  )).
	pkgA := #'ScopedCacheRefPkgA'.
	pkgB := #'ScopedCacheRefPkgB'.
	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #ScopedSenderClassA;
			package: pkgA ].
	model defineClass: [ :builder |
		builder
			superclassName: #Object;
			name: #ScopedSenderClassB;
			package: pkgB ].
	clsA := model classNamed: #ScopedSenderClassA.
	clsB := model classNamed: #ScopedSenderClassB.
	clsA compile: 'callerA ^ self targetProbeMessage' classified: #( #accessing ).
	clsB compile: 'callerB ^ self targetProbeMessage' classified: #( #accessing ).

	scopedA := model allReferencesTo: #targetProbeMessage inPackages: { pkgA }.
	self assert: scopedA size equals: 1.
	self assert: scopedA first modelClass equals: clsA.

	scopedB := model allReferencesTo: #targetProbeMessage inPackages: { pkgB }.
	self assert: scopedB size equals: 1.
	self assert: scopedB first modelClass equals: clsB.

	allRefs := model allReferencesTo: #targetProbeMessage.
	self assert: allRefs size equals: 2.

	scopedAfterAll := model allReferencesTo: #targetProbeMessage inPackages: { pkgA }.
	self assert: scopedAfterAll size equals: 1
]
