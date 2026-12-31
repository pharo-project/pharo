Extension { #name : 'NECPreferences' }

{ #category : '*NECompletion-Morphic' }
NECPreferences class >> availableEngines [

	^ CompletionEngine allSubclasses
]
