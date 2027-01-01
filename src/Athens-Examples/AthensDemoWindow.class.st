"
I am a simple window to display the Athens demo.

I show an Athens demo morph and two buttons to navigate the different demos.

Examples
-------------

	self open
"
Class {
	#name : 'AthensDemoWindow',
	#superclass : 'StandardWindow',
	#category : 'Athens-Examples-Morphic',
	#package : 'Athens-Examples',
	#tag : 'Morphic'
}

{ #category : 'instance creation' }
AthensDemoWindow class >> open [
	<script>

	^ self new
		open;
		yourself
]

{ #category : 'accessing' }
AthensDemoWindow >> initialExtent [

	^ 410 @ 442
]

{ #category : 'initialization' }
AthensDemoWindow >> initialize [

	| demo buttons |
	super initialize.
	demo := AthensDemoMorph new.
	buttons := self newRow: {
		self newButtonFor: demo action: #prevFigure label: 'Previous Figure' help: nil.
		self newButtonFor: demo action: #nextFigure label: 'Next Figure' help: nil }.
	self
		title: 'Athens demos';
		addMorph: demo fullFrame: (LayoutFrame identity bottomOffset: buttons minExtent y negated);
		addMorph: buttons fullFrame: (LayoutFrame identity
			topFraction: 1;
			topOffset: buttons minExtent y negated)
]
