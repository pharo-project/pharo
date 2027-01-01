Extension { #name : 'OrderedCollection' }

{ #category : '*Collections-Unordered' }
OrderedCollection >> removeDuplicates [
	"Remove the copies of elements, but keep the first occurrence of each and the same order.
	The receiver is compacted in place in one pass, then its tail is dropped at once, so the cost is linear."

	"#(7 42 7 42 9) asOrderedCollection removeDuplicates asArray >>> #(7 42 9)"

	"#(1 2 3) asOrderedCollection removeDuplicates asArray >>> #(1 2 3)"

	| seen keptCount |
	seen := Set new.
	keptCount := 0.
	1 to: self size do: [ :index |
		| each |
		each := self at: index.
		(seen includes: each) ifFalse: [
			seen add: each.
			keptCount := keptCount + 1.
			self at: keptCount put: each ] ].
	self removeLast: self size - keptCount
]
