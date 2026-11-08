file="nasalib-files.txt"
ANTLR := antlr-4.13.2-complete.jar

build-nasalib-decls:
	# prints a table reporting all declarations in nasalib
	cd .. && java -jar lib/$(ANTLR) -Dlanguage=Java PvsLanguage.g4 -o ./pvs-parser/javaTarget/out
	cd ../pvs-parser/javaTarget/out && javac -Xlint -classpath ../../../lib/$(ANTLR):./ *.java
	xargs < $(file) java -jar ../../../out/core/lib/PvsParser.jar > nasalib-decls.json

nasalib-lookup-table:
	rsync nasalib-decls.json ../../../out/core/nasalib-utils/
	node ../../../out/core/nasalib-utils/process-decls

nasalib-decls:
	make nasalib-lookup-table