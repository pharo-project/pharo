"
A concrete wrapper implementation that uses a rewrite expression to create a new node
"
Class {
	#name : 'ReRewriteTreeWrapper',
	#superclass : 'ReRewriteWrapper',
	#instVars : [
		'tree'
	],
	#category : 'Renraku-Rules-Rewrite',
	#package : 'Renraku',
	#tag : 'Rules-Rewrite'
}

{ #category : 'instance creation' }
ReRewriteTreeWrapper class >> on: aTree [

	^ self basicNew
		initializeTree: aTree;
		yourself
]

{ #category : 'initialization' }
ReRewriteTreeWrapper >> initializeTree: aTree [
	tree := aTree
]

{ #category : 'actions' }
ReRewriteTreeWrapper >> rewriten: aNode with: aMap [
	"Answer the replacement of aNode. It keeps the comments of aNode, which the pattern does not mention."

	| newNode |
	newNode := tree copyInContext: aMap.
	newNode copyCommentsFrom: aNode.
	^ newNode
]
