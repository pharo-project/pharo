"
Unit tests verifying that `SpIconPacksFetchPresenter` parses remote metadata strictly as JSON and does not instantiate arbitrary STON classes.
"
Class {
	#name : 'SpIconPacksFetchPresenterTest',
	#superclass : 'TestCase',
	#category : 'Tools-Tests-Base',
	#package : 'Tools-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
SpIconPacksFetchPresenterTest >> testFetchPacksParsesValidJsonAndRejectsPolymorphicSton [
	| savedJsonList presenterClass packs |
	savedJsonList := SpIconPacksFetchPresenter classVarNamed: #JSONList.
	[
		presenterClass := SpIconPacksFetchPresenter newAnonymousSubclass.
		presenterClass classSide compile: 'fetchJsonList ^ ''[{"name":"p0-test-icon-pack"}]'''.
		packs := presenterClass basicNew fetchPacks.
		self assert: packs size equals: 1.
		self assert: packs first name equals: 'p0-test-icon-pack'.

		presenterClass reset.
		presenterClass classSide compile: 'fetchJsonList ^ ''[{"name":Point[1,2]}]'''.
		packs := presenterClass basicNew fetchPacks.
		self assert: packs size equals: 1.
		self assert: packs first identicalTo: SmalltalkImage current ui icons ]
		ensure: [ SpIconPacksFetchPresenter jsonList: savedJsonList ]
]
