Class {
	#name : 'FTRootItemTest',
	#superclass : 'TestCase',
	#category : 'Morphic-Widgets-FastTable-Tests-Tree',
	#package : 'Morphic-Widgets-FastTable-Tests',
	#tag : 'Tree'
}

{ #category : 'tests' }
FTRootItemTest >> testUpdateDataDoesNotComputeUncomputedChildren [

	| computedCount dataSource |
	computedCount := 0.
	dataSource := FTTreeDataSource
		roots: #( #root )
		children: [ :each |
			computedCount := computedCount + 1.
			#(  ) ].

	dataSource rootItem updateData.

	self assert: computedCount equals: 0
]

{ #category : 'tests' }
FTRootItemTest >> testUpdateDataPropagatesThroughStaticBasicItem [

	| tree dynamicChild staticItem rootItem dataSource |
	tree := Dictionary new
		at: #dynamic put: #( #leaf1 );
		yourself.
	dynamicChild := FTBasicItem data: #dynamic from: nil.
	staticItem := FTStaticBasicItem new
		data: #static;
		children: { dynamicChild };
		yourself.
	rootItem := FTRootItem new
		children: { staticItem };
		yourself.
	dataSource := FTTreeDataSource
		root: rootItem
		children: [ :each | tree at: each ifAbsent: [ #(  ) ] ].

	self assert: (dynamicChild children collect: #data) equals: #( #leaf1 ).

	tree at: #dynamic put: #( #leaf1 #leaf2 ).
	dataSource rootItem updateData.

	self assert: (dynamicChild children collect: #data) equals: #( #leaf1 #leaf2 )
]

{ #category : 'tests' }
FTRootItemTest >> testUpdateDataResetsDescendantBasicItems [

	| tree dataSource rootChild grandChild |
	tree := Dictionary new
		at: #root put: #( #child );
		at: #child put: #( #leaf1 );
		yourself.
	dataSource := FTTreeDataSource
		roots: #( #root )
		children: [ :each | tree at: each ifAbsent: [ #(  ) ] ].

	rootChild := dataSource rootItem children first.
	grandChild := rootChild children first.
	self assert: (grandChild children collect: #data) equals: #( #leaf1 ).

	tree at: #child put: #( #leaf1 #leaf2 ).
	dataSource rootItem updateData.

	self assert: (grandChild children collect: #data) equals: #( #leaf1 #leaf2 ).
	self assert: (rootChild children first children collect: #data) equals: #( #leaf1 #leaf2 )
]
