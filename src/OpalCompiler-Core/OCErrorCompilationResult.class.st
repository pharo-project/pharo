Class {
	#name : 'OCErrorCompilationResult',
	#superclass : 'Object',
	#instVars : [
		'ast'
	],
	#category : 'OpalCompiler-Core-FrontEnd',
	#package : 'OpalCompiler-Core',
	#tag : 'FrontEnd'
}

{ #category : 'accessing' }
OCErrorCompilationResult >> ast [

	^ ast
]

{ #category : 'accessing' }
OCErrorCompilationResult >> ast: anObject [

	ast := anObject
]

{ #category : 'accessing' }
OCErrorCompilationResult >> compilationError [
	"The exception that describes this result, not signaled"

	^ OCCompilationError new
		  compilationResult: self;
		  yourself
]

{ #category : 'accessing' }
OCErrorCompilationResult >> errorNotices [
	"The notices that made the compilation fail, the most important first"

	^ ast allErrorNotices sorted
]

{ #category : 'testing' }
OCErrorCompilationResult >> isError [

	^ true
]

{ #category : 'testing' }
OCErrorCompilationResult >> signalError [

	^ self compilationError signal
]
