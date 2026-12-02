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
			package: 'Network-Protocols' with: [ spec requires: #( 'Network-Kernel' ) ];
			package: 'Network-MIME';
			package: 'Network-Tests' with: [ spec requires: #( 'Network-Kernel' 'Network-Protocols' 'Network-MIME' ) ].

		spec
			group: 'Core' with: #( 'Network-Kernel' 'Network-Protocols' );
			group: 'MIME' with: #( 'Network-MIME' );
			group: 'Tests' with: #( 'Network-Tests' ) ]
]
