Class {
	#name : 'BaselineOfZodiac',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfZodiac',
	#package : 'BaselineOfZodiac'
}

{ #category : 'baselines' }
BaselineOfZodiac >> baseline: spec [
	<baseline>
	spec for: #'common' do: [
		spec
			package: 'Zodiac-Core';
			package: 'Zodiac-Extra';
			package: 'Zodiac-Tests';
			package: 'Zinc-Zodiac-Tests'.

		spec
			group: 'Core' with: #( 'Zodiac-Core' 'Zodiac-Extra');
			group: 'Tests' with: #('Zodiac-Tests' 'Zinc-Zodiac-Tests');
			group: 'default' with: #('Core' 'Tests') ]
]
