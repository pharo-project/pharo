Class {
	#name : 'SDL2LibraryRunnerTest',
	#superclass : 'TestCase',
	#category : 'OSWindow-Tests',
	#package : 'OSWindow-Tests'
}

{ #category : 'tests' }
SDL2LibraryRunnerTest >> testObjCLibraryUsesMainThreadRunnerInWorkerMode [

	| subCls |
	subCls := ObjCLibrary newAnonymousSubclass.
	subCls compile: 'isRunningInWorkerThread ^ true'.
	self assert: subCls basicNew runner identicalTo: TFMainThreadRunner uniqueInstance
]

{ #category : 'tests' }
SDL2LibraryRunnerTest >> testObjCLibraryUsesSameThreadRunnerOutsideWorkerMode [

	| subCls |
	subCls := ObjCLibrary newAnonymousSubclass.
	subCls compile: 'isRunningInWorkerThread ^ false'.
	self assert: subCls basicNew runner identicalTo: TFSameThreadRunner uniqueInstance
]

{ #category : 'tests' }
SDL2LibraryRunnerTest >> testSDL2LibraryUsesMainThreadRunnerInWorkerMode [

	| subCls |
	subCls := SDL2Library newAnonymousSubclass.
	subCls compile: 'isRunningInWorkerThread ^ true'.
	self assert: subCls basicNew runner identicalTo: TFMainThreadRunner uniqueInstance
]

{ #category : 'tests' }
SDL2LibraryRunnerTest >> testSDL2LibraryUsesSameThreadRunnerOutsideWorkerMode [

	| subCls |
	subCls := SDL2Library newAnonymousSubclass.
	subCls compile: 'isRunningInWorkerThread ^ false'.
	self assert: subCls basicNew runner identicalTo: TFSameThreadRunner uniqueInstance
]
