"
I load the network kernel of Pharo: sockets and socket streams (Network-Kernel) and basic protocol clients (Network-Protocols).

Core: Network-Kernel, Network-Protocols.
"
Class {
	#name : 'BaselineOfNetwork',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfNetwork',
	#package : 'BaselineOfNetwork'
}

{ #category : 'baselines' }
BaselineOfNetwork >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			package: 'Network-Kernel';
			package: 'Network-Protocols' with: [ spec requires: #( 'Network-Kernel' ) ].

		spec group: 'Core' with: #( 'Network-Kernel' 'Network-Protocols' ) ]
]
