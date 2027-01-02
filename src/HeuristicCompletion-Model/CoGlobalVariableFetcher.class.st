"
I am a fetcher looking for globals in an environment.
"
Class {
	#name : 'CoGlobalVariableFetcher',
	#superclass : 'CoGlobalFetcher',
	#category : 'HeuristicCompletion-Model-Fetchers',
	#package : 'HeuristicCompletion-Model',
	#tag : 'Fetchers'
}

{ #category : 'enumerating' }
CoGlobalVariableFetcher >> completionClass: aClass [
	"we do not use this information but other alternatives such as the CoPackageGlobalVariable needs the completion class to start with."
	
]

{ #category : 'enumerating' }
CoGlobalVariableFetcher >> entriesDo: aBlock [
	"Enumerate the global names that start with the first character of the completion token, whatever their case, and let the bins of the result set choose among them: exact prefixes, abbreviations (Sde for StDebugger) and typos (SpPreseny for SpPresenter).
	A stricter enumeration, such as the names containing all the typed characters in order, would hide every typo with a wrong or swapped character."

	| token |
	token := filter completionString.
	self systemNavigation
		allGlobalNamesStartingWith: (token first: (token size min: 1))
		do: [ :e |
			aBlock value: ((CoGlobalEntry contents: e node: astNode)
				 fetcherName: self class name;
				 yourself) ]
		caseSensitive: false
]

{ #category : 'enumerating' }
CoGlobalVariableFetcher >> entriesDoWithToken: aBlock [

	| compl size |
	compl := filter completionString.
	size := compl size.
	
	self systemNavigation 
		allGlobalNamesStartingWith: (self tokenToCheckFrom: compl withSize: size ) 
		do:  [ :e |
				aBlock value: ((CoGlobalEntry contents: e node: astNode)
						 fetcherName: self class name;
						 yourself) ]
		caseSensitive: false
]
