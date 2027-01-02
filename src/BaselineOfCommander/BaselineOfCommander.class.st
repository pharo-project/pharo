Class {
	#name : 'BaselineOfCommander',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfCommander',
	#package : 'BaselineOfCommander'
}

{ #category : 'baselines' }
BaselineOfCommander >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'ClassAnnotation' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Keymapping' with: [ spec loads: #( 'Core' ) ];
			baseline: 'MorphicCore';
			package: #'Commander-Core'
			with: [ spec requires: #( ClassAnnotation ) ];
			package: #'Commander-Core-Tests'
			with: [ spec requires: #( #'Commander-Core' ) ];
			package: #'Commander-Activators-Shortcut'
			with: [ spec requires: #( #'Commander-Core' 'Keymapping' ) ];
			package: #'Commander-Activators-ContextMenu' with: [
			spec requires:
				#( #'Commander-Core' #'Commander-Activators-Shortcut' 'MorphicCore' ) ];
			package: #'Commander-Activators-DragAndDrop'
			with: [ spec requires: #( #'Commander-Core' ) ];
			package: #'Commander-Activators-WorldMenu' with: [
			spec requires:
				#( #'Commander-Activators-Shortcut'
				   #'Commander-Activators-ContextMenu' ) ];
			package: #'Commander-Activators-Mouse'
			with: [ spec requires: #( #'Commander-Core' 'MorphicCore' ) ];
			package: #'Commander-Activators-TextView' with: [
			spec requires: #( #'Commander-Activators-ContextMenu'
				   #'Commander-Activators-Mouse' ) ];
			package: #'Commander-Spec2-Compatibility'
			with: [ spec requires: #( #'Commander-Activators-Shortcut' ) ];
			package: #'Commander-Examples'.
		spec
			group: 'Core' with: #( #'Commander-Core' );
			group: 'AllActivators'
			with:
				#( #'Commander-Activators-Shortcut'
				   #'Commander-Activators-ContextMenu'
				   #'Commander-Activators-DragAndDrop'
				   #'Commander-Activators-WorldMenu'
				   #'Commander-Activators-TextView'
				   #'Commander-Activators-Mouse' );
			group: 'Tests' with: #( #'Commander-Core-Tests' );
			group: 'default'
			with:
				#( 'Core' 'AllActivators' 'Tests' 'Commander-Spec2-Compatibility' ) ]
]
