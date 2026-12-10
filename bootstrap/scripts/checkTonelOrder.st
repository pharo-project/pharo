"Verify that Tonel method definitions in .class.st / .trait.st / .extension.st files
follow TonelWriter's canonical method order:
  - *.class.st / *.trait.st: class-side methods first, then instance-side methods,
    each sorted in ascending ASCII selector order (a selector < b selector).
  - *.extension.st: all methods sorted in ascending ASCII selector order,
    with class-side before instance-side on equal selectors.

Usage:
  pharo <image> st --quit checkTonelOrder.st [path-to-src-dir]"

| args targetPath rootDir stdout stderr tonelFiles violations checked formatMethod isBefore |
stdout := ZnCharacterWriteStream on: Stdio stdout encoding: 'utf8'.
stderr := ZnCharacterWriteStream on: Stdio stderr encoding: 'utf8'.

args := CommandLineArguments new arguments.
targetPath := (args isEmpty
	or: [ (args last beginsWith: '-')
		or: [ args last endsWith: 'checkTonelOrder.st' ] ])
	ifTrue: [ 'src' ]
	ifFalse: [ args last ].
rootDir := targetPath asFileReference.

rootDir exists ifFalse: [
	stderr
		nextPutAll: 'ERROR: Path not found: ';
		nextPutAll: rootDir pathString;
		lf;
		flush.
	Smalltalk exitFailure ].

formatMethod := [ :methodDef |
	methodDef classIsMeta
		ifTrue: [ 'class >> ' , methodDef selector asString ]
		ifFalse: [ '>> ' , methodDef selector asString ] ].

isBefore := [ :file :prev :cur |
	(file basename endsWith: '.extension.st')
		ifTrue: [
			prev selector < cur selector
				or: [ prev selector = cur selector
					and: [ prev classIsMeta or: [ cur classIsMeta not ] ] ] ]
		ifFalse: [
			prev classIsMeta = cur classIsMeta
				ifTrue: [ prev selector <= cur selector ]
				ifFalse: [ prev classIsMeta ] ] ].

tonelFiles := (rootDir isDirectory
	ifTrue: [
		rootDir allChildren select: [ :each |
			each isFile and: [
				(each basename endsWith: '.class.st')
					or: [ (each basename endsWith: '.trait.st')
						or: [ each basename endsWith: '.extension.st' ] ] ] ] ]
	ifFalse: [ { rootDir } ])
	sorted: [ :a :b | a pathString < b pathString ].

checked := 0.
violations := OrderedCollection new.

tonelFiles do: [ :file |
	| definitions methods |
	checked := checked + 1.
	definitions := file readStreamDo: [ :stream |
		TonelParser parseStream: stream ].
	methods := definitions select: #isMethodDefinition.
	2 to: methods size do: [ :index |
		| prev cur |
		prev := methods at: index - 1.
		cur := methods at: index.
		(isBefore value: file value: prev value: cur) ifFalse: [
			violations add: (String streamContents: [ :out |
				out
					nextPutAll: file pathString;
					nextPutAll: ': ';
					nextPutAll: (formatMethod value: cur);
					nextPutAll: ' appears after ';
					nextPutAll: (formatMethod value: prev) ]) ] ] ].

violations ifNotEmpty: [
	violations do: [ :msg |
		stderr
			nextPutAll: msg;
			lf ].
	stderr
		nextPutAll: 'Found ';
		nextPutAll: violations size asString;
		nextPutAll: ' Tonel method order violation(s) across ';
		nextPutAll: checked asString;
		nextPutAll: ' file(s).';
		lf;
		flush.
	Smalltalk exitFailure ].

stdout
	nextPutAll: 'Tonel method order OK (';
	nextPutAll: checked asString;
	nextPutAll: ' files checked).';
	lf;
	flush.
