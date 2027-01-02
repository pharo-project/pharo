Extension { #name : 'Context' }

{ #category : '*Reflectivity' }
Context >> blockOf: aCompiledMethod replacing: aCompiledBlock [
	"Answer the block of aCompiledMethod that takes the place of aCompiledBlock, a block of the method aCompiledMethod replaces.
	The blocks are matched by their position in their methods, not by their ASTs: the AST of aCompiledBlock is looked up by its pc in the AST of its method. Once links are installed, that AST is the one of aCompiledMethod, with other pcs, so the lookup can answer another node, even the method node.
	Like #computePCForNewMethod:, this assumes that aCompiledMethod only adds bytecodes, not blocks"

	| oldBlocks newBlocks |
	oldBlocks := OrderedCollection new.
	aCompiledBlock method allBlocksDo: [ :each | oldBlocks add: each ].
	newBlocks := OrderedCollection new.
	aCompiledMethod allBlocksDo: [ :each | newBlocks add: each ].
	^ newBlocks at: (oldBlocks identityIndexOf: aCompiledBlock)
]

{ #category : '*Reflectivity' }
Context >> comparableDescriptionOf: aSymbolicBytecode [
	"The description of aSymbolicBytecode, without the block a fullClosure bytecode pushes.
	That block prints its source, which it looks up by its pc in the AST of its method. For a block of a method replaced by links, that AST is the one of the new method, with other pcs, so the block can print the source of another node, and would not match its new version"

	| description |
	description := aSymbolicBytecode description.
	^ (description beginsWith: 'fullClosure:')
		  ifTrue: [ 'fullClosure: NumCopied: ' , (description substrings: ' ') last ]
		  ifFalse: [ description ]
]

{ #category : '*Reflectivity' }
Context >> computePCForNewMethod: aCompiledMethod [

	| offset currentSymbolicBytecodes newSymbolicBytecodes currentSymbolicBytecodeIndex newSymbolicBytecodeIndex currentBytecode newBytecode |
	"This method makes the assumption that the new method only adds bytecodes to the old one, and does not remove any bytecode of the old method"
	offset := self pc - self startpc.
	newSymbolicBytecodes := aCompiledMethod symbolicBytecodes.
	currentSymbolicBytecodes := self compiledCode symbolicBytecodes
		                            select: [ :bytecode |
		                            bytecode offset <= self pc ].
	currentSymbolicBytecodeIndex := 1.
	currentBytecode := currentSymbolicBytecodes at:
		                   currentSymbolicBytecodeIndex.
	newSymbolicBytecodeIndex := 1.
	newBytecode := newSymbolicBytecodes at: newSymbolicBytecodeIndex.
	[ "While all bytecodes from current method have not been found in new method:"
	currentSymbolicBytecodeIndex < currentSymbolicBytecodes size "=" ]
		whileTrue: [ "If the two bytecodes are the same, then no offset need to be added, else it means a bytecode has been added in the new method and the offset should be increased by the size of this bytecode:"
			currentBytecode := currentSymbolicBytecodes at:
				                   currentSymbolicBytecodeIndex.
			newBytecode := newSymbolicBytecodes at: newSymbolicBytecodeIndex.
			(self
				 currentBytecode: currentBytecode
				 equalsToNewBytecode: newBytecode
				 withCurrents: self compiledCode symbolicBytecodes
				 withNews: aCompiledMethod symbolicBytecodes)
				ifTrue: [
				currentSymbolicBytecodeIndex := currentSymbolicBytecodeIndex + 1 ]
				ifFalse: [ offset := offset + newBytecode bytes size ].
			newSymbolicBytecodeIndex := newSymbolicBytecodeIndex + 1 ].
	^ aCompiledMethod initialPC + offset
]

{ #category : '*Reflectivity' }
Context >> currentBytecode: currentBytecode equalsToNewBytecode: newBytecode withCurrents: currentSymbolicBytecodes withNews: newSymbolicBytecodes [

	| result |
	result := (self comparableDescriptionOf: currentBytecode) = (self comparableDescriptionOf: newBytecode).
	^ result
		  ifTrue: [ true ]
		  ifFalse: [
			  ((currentBytecode description beginsWith: 'jump') and: [
				   newBytecode description beginsWith: 'jump' ])
				  ifFalse: [ false ]
				  ifTrue: [
					  | currentSplitDescription newSplitDescription |
					  currentSplitDescription := $: split:
						                             currentBytecode description.
					  newSplitDescription := $: split: newBytecode description.
					  (currentSplitDescription size = 2 and: [
						   newSplitDescription size = 2 and: [
							   currentSplitDescription first = newSplitDescription first ] ])
						  ifFalse: [ false ]
						  ifTrue: [
							  | currentJumpPc newJumpPc currentJumpBytecode newJumpBytecode |
							  currentJumpPc := (currentSplitDescription at: 2) asInteger.
							  newJumpPc := (newSplitDescription at: 2) asInteger.
							  currentJumpBytecode := currentSymbolicBytecodes
								                         detect: [ :csb |
								                         csb offset = currentJumpPc ]
								                         ifNone: [ ^ false ].
							  newJumpBytecode := newSymbolicBytecodes
								                     detect: [ :nsb | nsb offset = newJumpPc ]
								                     ifNone: [ ^ false ].
							  self
								  currentBytecode: currentJumpBytecode
								  equalsToNewBytecode: newJumpBytecode
								  withCurrents: currentSymbolicBytecodes
								  withNews: newSymbolicBytecodes ] ] ]
]

{ #category : '*Reflectivity' }
Context >> method: aCompiledMethod [

	| compiledCode |
	compiledCode := method isCompiledBlock
		                ifTrue: [ self blockOf: aCompiledMethod replacing: method ]
		                ifFalse: [ aCompiledMethod ].

	1 to: self stackPtr do: [ :index |
		| obj |
		obj := self at: index.
		obj isClosure ifTrue: [
			obj compiledBlock: (self blockOf: aCompiledMethod replacing: obj compiledBlock) ] ].

	pc := self computePCForNewMethod: compiledCode.
	method := compiledCode.
	closureOrNil ifNotNil: [
		closureOrNil compiledBlock: compiledCode ]
]
