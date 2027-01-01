"
The ASTCache is queried when we request the ast (via #ast) of a CompiledMethod.
If the AST has already been requested before, the cache will return it.

To create the AST for a method initially, the cache uses a strategy pattern. 

This RF strategy will take the AST from the ReflectiveMethod, should it have been created (due to MetaLinks installed on the AST).

The side effect is that the AST of these methods will survive a ASTCache reset and thus image restart.
"
Class {
	#name : 'RFReflectivityASTCacheStrategy',
	#superclass : 'Object',
	#category : 'Reflectivity-Compiler',
	#package : 'Reflectivity',
	#tag : 'Compiler'
}

{ #category : 'system announcements' }
RFReflectivityASTCacheStrategy class >> handleMethodModified: aMethodModified [

	"A method has been modified.
	Remove it from the AST cache if there.
	If absent do nothing

	BC-AST mapping will be recomputed on demand"
	
	OCASTCache default removeKey: aMethodModified oldMethod ifAbsent: nil
]

{ #category : 'class initialization' }
RFReflectivityASTCacheStrategy class >> initialize [

	self subscribeToMethodModified
]

{ #category : 'system announcements' }
RFReflectivityASTCacheStrategy class >> subscribeToMethodModified [

	<script>
	self codeChangeAnnouncer weak
		when: MethodModified
		send: #handleMethodModified:
		to: self
]

{ #category : 'accessing' }
RFReflectivityASTCacheStrategy >> getASTFor: aCompiledMethod [
	^ aCompiledMethod reflectiveMethod
		ifNil: [ aCompiledMethod parseTree ]
		ifNotNil: [ :rfMethod | rfMethod ast ]
]
