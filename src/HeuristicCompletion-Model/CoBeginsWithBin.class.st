"
I am the bin of the entries beginning with the completion token, as decided by the begins-with filter itself (case sensitive or not). I come first in a `CoBinnedResultSet`. See `CoResultBin` for my life cycle.

## Examples

```
CoBeginsWithBin instanceOnMistypedDegree
```
"
Class {
	#name : 'CoBeginsWithBin',
	#superclass : 'CoResultBin',
	#category : 'HeuristicCompletion-Model-Core',
	#package : 'HeuristicCompletion-Model',
	#tag : 'Core'
}

{ #category : 'instances' }
CoBeginsWithBin class >> instanceOnMistypedDegree [

	<sampleInstance>
	| bin |
	bin := self new.
	self addDemoEntriesTo: bin.
	^ bin
]

{ #category : 'testing' }
CoBeginsWithBin >> accepts: anEntry for: aFilter [

	^ aFilter accepts: anEntry
]
