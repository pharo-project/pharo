"
Security and unit tests for `WebBrowser` and `NativeBrowserOpenVisitor` verifying protection against OS shell command injection, argument/flag injection, NUL/control characters, and unsafe URL schemes.
"
Class {
	#name : 'BrowserCommandInjectionTest',
	#superclass : 'TestCase',
	#category : 'Morphic-Desktop-Tests',
	#package : 'Morphic-Desktop-Tests'
}

{ #category : 'private' }
BrowserCommandInjectionTest >> nativeBrowserVisitorClassOrSkip [

	^ self class environment
		at: #NativeBrowserOpenVisitor
		ifAbsent: [ self skip ]
]

{ #category : 'tests' }
BrowserCommandInjectionTest >> testNativeBrowserEscapesShellMetacharactersWithoutExecution [
	| visitorClass canary maliciousDir visitor unixCmd macCmd |
	visitorClass := self nativeBrowserVisitorClassOrSkip.
	canary := FileReference newTempFilePrefix: 'pharo-nb-canary-' suffix: '.tmp'.
	canary ensureDelete.
	maliciousDir := (FileLocator temp / ('pharo-nb-dir "$(touch ' , canary fullName , ')" ''`touch ' , canary fullName , '`'' ; echo pwned')) asFileReference.
	[
		maliciousDir ensureCreateDirectory.
		visitor := visitorClass new
			pathString: maliciousDir fullName;
			yourself.
		unixCmd := visitor commandForUnix.
		macCmd := visitor commandForMacOS.
		self assert: (unixCmd beginsWith: 'xdg-open ''').
		self assert: (macCmd beginsWith: 'open ''').

		OSPlatform current isWindows ifFalse: [
			| status |
			"Replace the leading launcher binary with `true` so /bin/sh parses the exact generated argument token without opening a GUI window"
			status := LibC system: ('true' , (unixCmd allButFirst: 'xdg-open' size)).
			self assert: status equals: 0.
			self deny: canary exists.

			status := LibC system: ('true' , (macCmd allButFirst: 'open' size)).
			self assert: status equals: 0.
			self deny: canary exists ] ]
		ensure: [
			canary ensureDelete.
			maliciousDir ensureDeleteAll ]
]

{ #category : 'tests' }
BrowserCommandInjectionTest >> testNativeBrowserPreventsFlagAndNullInjection [
	| visitorClass visitor |
	visitorClass := self nativeBrowserVisitorClassOrSkip.
	visitor := visitorClass new pathString: '-aCalculator'; yourself.
	self assert: visitor commandForMacOS equals: 'open ''./-aCalculator'''.
	self assert: visitor commandForUnix equals: 'xdg-open ''./-aCalculator'''.

	self
		should: [ (visitorClass new pathString: ''; yourself) commandForUnix ]
		raise: Error.
	self
		should: [ (visitorClass new pathString: nil; yourself) commandForMacOS ]
		raise: Error.
	self
		should: [
			(visitorClass new
				pathString: '/tmp/foo' , (String with: Character null) , 'bar';
				yourself) commandForUnix ]
		raise: Error
]

{ #category : 'tests' }
BrowserCommandInjectionTest >> testWebBrowserEscapesLegalSingleQuotesAndMetacharactersWithoutExecution [
	| webBrowserClass canary hostileUrl browser unixCmd macCmd |
	webBrowserClass := self webBrowserClassOrSkip.
	canary := FileReference newTempFilePrefix: 'pharo-wb-canary-' suffix: '.tmp'.
	canary ensureDelete.
	hostileUrl := 'https://example.com/search?q=''$(touch ' , canary fullName , ')''&b="$(touch ' , canary fullName , ')"&c=`touch ' , canary fullName , '`'.
	[
		browser := webBrowserClass new url: hostileUrl; yourself.
		unixCmd := browser commandForUnix.
		macCmd := browser commandForMacOS.
		self assert: (unixCmd beginsWith: 'xdg-open ''').
		self assert: (unixCmd endsWith: ''' &').
		self assert: (macCmd beginsWith: 'open ''').

		OSPlatform current isWindows ifFalse: [
			| status syncUnixCmd |
			syncUnixCmd := unixCmd allButLast: 2. "strip trailing ' &' so /bin/sh finishes synchronously before checking canary"
			status := LibC system: ('true' , (syncUnixCmd allButFirst: 'xdg-open' size)).
			self assert: status equals: 0.
			self deny: canary exists.

			status := LibC system: ('true' , (macCmd allButFirst: 'open' size)).
			self assert: status equals: 0.
			self deny: canary exists ] ]
		ensure: [ canary ensureDelete ]
]

{ #category : 'tests' }
BrowserCommandInjectionTest >> testWebBrowserRejectsUnsafeSchemesControlCharsAndFlags [
	| webBrowserClass winProbeClass |
	webBrowserClass := self webBrowserClassOrSkip.
	winProbeClass := webBrowserClass newAnonymousSubclass
		compile: 'shellExecute: op file: f parameters: p directory: d show: s ^ f';
		yourself.
	#(
		''
		'http://'
		'https://'
		'mailto:'
		'javascript:alert(1)'
		'file:///C:/Windows/System32/calc.exe'
		'calc.exe'
		'\\attacker\share\payload.exe'
		'-a Calculator'
		'--version'
	) do: [ :unsafe |
		self
			should: [ (webBrowserClass new url: unsafe; yourself) commandForUnix ]
			raise: Error.
		self
			should: [ (webBrowserClass new url: unsafe; yourself) commandForMacOS ]
			raise: Error.
		self
			should: [ (winProbeClass new url: unsafe; yourself) visitWindows: nil ]
			raise: Error ].

	self should: [ webBrowserClass openOn: nil ] raise: Error.
	self
		should: [
			(webBrowserClass new
				url: 'https://example.com/' , (String with: Character lf) , 'touch /tmp/x';
				yourself) commandForUnix ]
		raise: Error.
	self
		should: [
			(webBrowserClass new
				url: 'https://example.com/' , (String with: Character null);
				yourself) commandForMacOS ]
		raise: Error.

	self assert: ((webBrowserClass new url: 'HTTPS://Pharo.org/download' asZnUrl; yourself) commandForMacOS) equals: 'open ''https://pharo.org/download'''.
	self assert: ((webBrowserClass new url: 'mailto:dev@pharo.org'; yourself) commandForMacOS) equals: 'open ''mailto:dev@pharo.org'''.
	self assert: ((winProbeClass new url: 'https://pharo.org'; yourself) visitWindows: nil) equals: 'https://pharo.org'
]

{ #category : 'private' }
BrowserCommandInjectionTest >> webBrowserClassOrSkip [

	^ self class environment
		at: #WebBrowser
		ifAbsent: [ self skip ]
]
