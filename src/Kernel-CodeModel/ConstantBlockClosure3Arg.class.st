"
3-arg block
"
Class {
	#name : 'ConstantBlockClosure3Arg',
	#superclass : 'ConstantBlockClosure',
	#type : 'variable',
	#category : 'Kernel-CodeModel-Methods',
	#package : 'Kernel-CodeModel',
	#tag : 'Methods'
}

{ #category : 'evaluating' }
ConstantBlockClosure3Arg >> cull: anArg [
	self numArgsError: 1
]

{ #category : 'evaluating' }
ConstantBlockClosure3Arg >> cull: firstArg cull: secondArg [
	self numArgsError: 2
]

{ #category : 'evaluating' }
ConstantBlockClosure3Arg >> value [
	self numArgsError: 0
]

{ #category : 'evaluating' }
ConstantBlockClosure3Arg >> value: firstArg value: secondArg value: thirdArg [
	^literal
]

{ #category : 'evaluating' }
ConstantBlockClosure3Arg >> valueWithArguments: anArray [
	(anArray size ~= 3) ifTrue: [self numArgsError: anArray size].
	^literal
]
