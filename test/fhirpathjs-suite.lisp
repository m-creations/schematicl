;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:schematicl-fhirpath/fhirpathjs
  (:use #:cl)
  (:local-nicknames (#:fhirpath #:schematicl-fhirpath))
  (:export #:run-suite))

(in-package #:schematicl-fhirpath/fhirpathjs)

(defun %cases-dir ()
  (merge-pathnames "vendor/fhirpathjs/"
                   (asdf:system-source-directory "schematicl-fhirpath")))

(defvar *skips* (make-hash-table :test #'equal))

(defun %skip (reason &rest keys)
  (dolist (key keys)
    (setf (gethash key *skips*) reason)))

;;; Carried over from the battery's first skip list. Its two
;;; Extension-typing skips are gone: schematicl's type layer answers
;;; both of them correctly.
(%skip "DSTU2 model typing (this engine ships the R4 model only)"
       "6.3_types :: ** Check if the nested nodes in the DSTU2 model are of the correct type")
(%skip "fhirpath.js compares null-valued primitives by their (absent) value in subsetOf/supersetOf, but by node in distinct() — its own fixtures disagree, and this engine keeps the node reading everywhere (these two passed before item 4 only because the nulls were invisible)"
       "5.1_existence :: ** subsetOf for collections with null values (2)"
       "5.1_existence :: ** supersetOf for collections with null values (1)")

(%skip "Integer64: the R5 nnnL literal and the Long/integer64 types are outside this engine's grammar"
       "4.1_literals :: -7L"
       "5.5_conversion :: ** Long to int"
       "5.5_conversion :: ** int to Long"
       "5.5_conversion :: ** str to Long"
       "5.5_conversion :: ** Bool to Long"
       "5.5_conversion :: ** Long to decimal"
       "5.5_conversion :: ** 1L to boolean"
       "5.5_conversion :: ** 0L to boolean"
       "5.5_conversion :: ** 2L to boolean"
       "5.7_math :: ** Can take the absolute value of a negative long number"
       "5.7_math :: ** Can take the absolute value of a positive long number"
       "6.2_comparision :: less than, with long numbers"
       "6.2_comparision :: less than, with long number and integer"
       "6.2_comparision :: less than, with long number and decimal"
       "6.2_comparision :: greater than, with long numbers"
       "6.2_comparision :: greater than, with long number and integer"
       "6.2_comparision :: greater than, with long number and decimal"
       "6.2_comparision :: greater or equal than, with long numbers"
       "6.2_comparision :: greater or equal than, with long number and integer"
       "6.2_comparision :: greater or equal than, with long number and decimal"
       "6.2_comparision :: less than or equal, with long numbers"
       "6.2_comparision :: less than or equal, with long number and integer"
       "6.2_comparision :: less than or equal, with long number and decimal"
       "6.3_types :: ** is long integer"
       "6.6_math :: ** The precision of multiplying a long integer by a decimal number"
       "6.6_math :: ** Can multiply two long number literals"
       "6.6_math :: ** Can multiply a long number literal by a number literal"
       "6.6_math :: ** Can multiply a number literal by a long number literal"
       "6.6_math :: ** Can multiply a long number literal by a decimal literal"
       "6.6_math :: ** Can multiply a decimal literal by a long number literal"
       "6.6_math :: ** Can multiplying a long number by a quantity (1)"
       "6.6_math :: ** Can multiplying a long number by a quantity (2)"
       "6.6_math :: ** The precision of dividing a decimal number by a long integer"
       "6.6_math :: ** Can divide two long number literals"
       "6.6_math :: ** Can divide a long number literal by a number literal"
       "6.6_math :: ** Can divide a long number literal by a decimal literal"
       "6.6_math :: ** Can divide a decimal literal by a long number literal"
       "6.6_math :: ** Can dividing a long number by a quantity (1)"
       "6.6_math :: ** Can dividing a long number by a quantity (2)"
       "6.6_math :: ** Error dividing a Quantity literal by a long number literal"
       "6.6_math :: ** Empty result when dividing by zero (1)"
       "6.6_math :: ** Empty result when dividing by zero (2)"
       "6.6_math :: ** Empty result when dividing by zero (3)"
       "6.6_math :: ** The precision of adding a long integer and a decimal number"
       "6.6_math :: ** Can add two long number literals"
       "6.6_math :: ** Can add a number literal to a long number literal"
       "6.6_math :: ** Can add a long number literal to a number literal"
       "6.6_math :: ** Can add a long number literal to a number literal #2"
       "6.6_math :: ** Can add a decimal literal to a long number literal"
       "6.6_math :: ** Adding a long number literal to a Quantity literal"
       "6.6_math :: ** Adding a Quantity literal to a long number literal"
       "6.6_math :: ** The precision of subtracting a decimal number from a long integer"
       "6.6_math :: ** Can subtract two long number literals"
       "6.6_math :: ** Can subtract a number literal from a long number literal"
       "6.6_math :: ** Can subtract a long number literal to a number literal"
       "6.6_math :: ** Can subtract a long number literal to a number literal #2"
       "6.6_math :: ** Can subtract a decimal literal from a long number literal"
       "6.6_math :: ** Subtracting a long number literal from a Quantity literal"
       "6.6_math :: ** Subtracting a Quantity literal from a long number literal"
       "6.6_math :: ** The precision of subtracting a long number from a quantity"
       "6.6_math :: ** The precision of subtracting a quantity from a long number"
       "6.6_math :: ** Can div two long number literals"
       "6.6_math :: ** Can div a long number literal by a number literal"
       "6.6_math :: ** Can div a long number literal by a decimal literal"
       "6.6_math :: ** Can div a decimal number by a long number"
       "6.6_math :: ** Dividing a Quantity literal by a long number literal"
       "6.6_math :: ** Can mod two long number literals"
       "6.6_math :: ** Can mod a long number literal by a number literal"
       "6.6_math :: ** Can mod a long number literal by a decimal literal"
       "6.6_math :: ** The precision of modding a decimal number by a long integer"
       "6.6_math :: ** Can mod a long number literal by a decimal literal #2"
       "6.6_math :: ** Dividing a Quantity literal by a long number literal #2"
       "bigint :: ** check if value[x] is of type integer64"
       "bigint :: ** check if the value in value[x] is actually stored as a BigInt")

(%skip "repeat() eliminates duplicates by identity, so a collection of quantities collapses to nothing (unrelated to units: `(3 'm').combine(3 'm').repeat($this)` is empty too)"
       "5.2_filtering_and_projection :: ** should use year-to-month conversion factor (https://hl7.org/fhirpath/#equals)"
       "5.2_filtering_and_projection :: ** should compare quantities for equality (https://hl7.org/fhirpath/#equals)")

;;; The annum case below needs toQuantity('seconds') to convert a
;;; calendar year to the definite scale at all, which is the
;;; target-unit argument this engine does not take; its year/month
;;; factor question never arises here.
(%skip "quantity values expose no .value/.unit members, and toQuantity() takes no target-unit argument"
       "6.6_math :: ** Changing the places of the terms may change the sum because of the year/month conversion factor"
       "4.1_literals :: (2 years).value"
       "6.6_math :: ** The precision of multiplying two quantities"
       "6.6_math :: ** The precision of multiplying a quantity by a number"
       "6.6_math :: ** The precision of multiplying a number by a quantity"
       "6.6_math :: ** The precision of dividing two quantities"
       "6.6_math :: ** The precision of dividing a quantity by a number"
       "6.6_math :: ** The precision of adding two quantities"
       "6.6_math :: ** The precision of adding a number and a quantity"
       "6.6_math :: ** The precision of adding a quantity and a number"
       "6.6_math :: ** Changing the places of the terms does not change the sum"
       "6.6_math :: ** The precision of subtracting two quantities"
       "6.6_math :: ** The precision of subtracting a decimal number from a quantity")

(%skip "the math functions do not accept a Quantity focus"
       "5.7_math :: ** Can round a quantity upward to its nearest integer value while keeping the same unit"
       "5.7_math :: ** Can round a quantity downward to its nearest integer value while keeping the same unit"
       "5.7_math :: ** Can round a quantity with a given accuracy while keeping the same unit"
       "5.7_math :: ** Can return the integer part of a negative quantity while keeping the same unit")

(%skip "phase-4 material: @-literal component ranges (month 13, 31 February, hour 25) are not validated"
       "4.1_literals :: @2019-00"
       "4.1_literals :: @2019-13"
       "4.1_literals :: @2019-01-00"
       "4.1_literals :: @2019-01-32"
       "4.1_literals :: @2019-02-29"
       "4.1_literals :: @2019-04-31"
       "4.1_literals :: @2019-02-29T12:00"
       "4.1_literals :: @2024-01-31T23:60:00Z"
       "4.1_literals :: @2024-01-31T23:59:61Z"
       "4.1_literals :: @2024-01-31T23:59:59+14:01"
       "4.1_literals :: @T25:00"
       "4.1_literals :: @T12:60"
       "4.1_literals :: @T12:30:61")

(%skip "regular-expression divergence: the two-argument matches(pattern, flags) form, and $n backreferences in replaceMatches"
       "5.6_string_manipulation :: ** matches with flags - case insensitive"
       "5.6_string_manipulation :: ** matches with flags - multiline"
       "5.6_string_manipulation :: ** matches with flags - invalid flag throws error"
       "5.6_string_manipulation :: ** matches with flags - invalid x flag throws error"
       "5.6_string_manipulation :: ** matches with flags - combined im"
       "5.6_string_manipulation :: ** matchesFull with flags - case insensitive"
       "5.6_string_manipulation :: ** matchesFull with flags - multiline anchors"
       "5.6_string_manipulation :: ** matchesFull with flags - invalid flag throws error"
       "5.6_string_manipulation :: ** matchesFull with flags - invalid x flag throws error"
       "5.6_string_manipulation :: ** replaceMatches 3"
       "5.6_string_manipulation :: ** replaceMatches replaces each match"
       "5.6_string_manipulation :: ** replaceMatches with a unicode character class escape")

(%skip "string-literal escapes: surrogate pairs are not combined, and a malformed \\u escape errors instead of degrading to text"
       "4.1_literals :: '\\uD83E\\uDDB6\\uD83D\\uDCA9'"
       "4.1_literals :: '\\u12'"
       "4.1_literals :: '\\u123'"
       "4.1_literals :: '\\u12G4'"
       "4.1_literals :: '\\uZZZZ'"
       "4.1_literals :: `bad\\u12`"
       "4.1_literals :: `bad\\u123`"
       "4.1_literals :: `bad\\u12G4`"
       "4.1_literals :: `bad\\uZZZZ`"
       "5.6_string_manipulation :: ** testEscapeUnescape 2u-slash")

(%skip "extra arguments to the unary math functions are ignored where fhirpath.js errors"
       "5.7_math :: ** Error taking the absolute value due to too many input parameters"
       "5.7_math :: ** Error rounding a number due to too many input parameters"
       "5.7_math :: ** Error exponentiation due to too many input parameters"
       "5.7_math :: ** Error rounding a number due to too many input parameters #2"
       "5.7_math :: ** Error taking logarithm due to too many input parameters"
       "5.7_math :: ** Error taking square root due to too many input parameters"
       "5.7_math :: ** Error taking integer part due to too many input parameters")

(%skip "the R4 model's subsumption does not carry the abstract Element/BackboneElement supertypes"
       "6.3_types :: ** valueQuantity.value is Element"
       "6.3_types :: ** Patient.contact is BackboneElement"
       "6.3_types :: ** Patient.contact is Element"
       "6.3_types :: ** StructureDefinition.snapshot.element.type is Element"
       "6.3_types :: ** as Coding"
       "6.3_types :: ** as Element")

(%skip "the spec's singleton-evaluation error where fhirpath.js answers empty or truthy"
       "5.5_conversion :: ** collection to int"
       "5.5_conversion :: ** collection to Long"
       "5.5_conversion :: ** collection to decimal"
       "5.5_conversion :: ** collection to boolean"
       "simple :: Patient.name.exists(given)")

(%skip "children() over model-typed backbones, and its element order"
       "5.8_tree_navigation :: ** children() processes a child node that has only a property starting with _"
       "5.8_tree_navigation :: ** children() on a resource should not treat the resourceType property as a child")

(%skip "strict model navigation errors where fhirpath.js answers empty - load-bearing for the compiled tier's dom-3 static pass"
       "6.3_types :: ** descendants() returns resource nodes with the correct data types (1)")

(%skip "join() renders non-string items instead of erroring"
       "5.6_string_manipulation :: ** join string with date throws error")

(%skip "lastIndexOf() is not implemented"
       "5.6_string_manipulation :: ** lastIndexOf on a literal string abcabc")

(%skip "decode('hex') truncates an odd-length input instead of erroring"
       "5.6_string_manipulation :: ** uneven number of chars, so throws an error")

(%skip "power() with a fractional exponent carries double-float rounding"
       "5.7_math :: ** The precision of the power() operation with a fractional exponent")

(%skip "ofType() with a type name outside the model answers empty where fhirpath.js errors"
       "5.2_filtering_and_projection :: ** object (not fhir)")

(%skip "{} = {} is empty per the spec; fhirpath.js reports true"
       "simple :: Patient.name.given.select($this.length) = Patient.name.given.select(length)")

(%skip "grouped cases: the type factory %factory is not built"
       "6.1_equality :: should take into account extensions for date values"
       "factory :: ** create a base64Binary without an extension"
       "factory :: ** create a base64Binary with an extension"
       "factory :: ** create a boolean without an extension"
       "factory :: ** create a boolean with an extension"
       "factory :: ** create a canonical without an extension"
       "factory :: ** create a canonical with an extension"
       "factory :: ** create a code without an extension"
       "factory :: ** create a code with an extension"
       "factory :: ** create a date without an extension"
       "factory :: ** create a date with an extension"
       "factory :: ** create a dateTime without an extension"
       "factory :: ** create a dateTime with an extension"
       "factory :: ** create a decimal without an extension"
       "factory :: ** create a decimal with an extension"
       "factory :: ** create an id without an extension"
       "factory :: ** create an id with an extension"
       "factory :: ** create an instant without an extension"
       "factory :: ** create an instant with an extension"
       "factory :: ** create an integer without an extension"
       "factory :: ** create an integer with an extension"
       "factory :: ** create an integer64 without an extension"
       "factory :: ** create an integer64 with an extension"
       "factory :: ** create a markdown without an extension"
       "factory :: ** create a markdown with an extension"
       "factory :: ** create an oid without an extension"
       "factory :: ** create an oid with an extension"
       "factory :: ** create a string without an extension"
       "factory :: ** create a string with an extension"
       "factory :: ** create a positiveInt without an extension"
       "factory :: ** create a positiveInt with an extension"
       "factory :: ** create a time without an extension"
       "factory :: ** create a time with an extension"
       "factory :: ** create a unsignedInt without an extension"
       "factory :: ** create a unsignedInt with an extension"
       "factory :: ** create a uri without an extension"
       "factory :: ** create a uri with an extension"
       "factory :: ** create a url without an extension"
       "factory :: ** create a url with an extension"
       "factory :: ** create a uuid without an extension"
       "factory :: ** create a uuid with an extension"
       "factory :: ** create an extension of the string data type"
       "factory :: ** create an extension of the integer data type"
       "factory :: ** create an extension of the decimal data type"
       "factory :: ** create an extension of the code data type"
       "factory :: ** created an Identifier"
       "factory :: ** created an Identifier without system"
       "factory :: ** created a HumanName"
       "factory :: ** created a ContactPoint"
       "factory :: ** created an Address"
       "factory :: ** created a Quantity using a string value"
       "factory :: ** created a Quantity using a number value"
       "factory :: ** created a Quantity without system"
       "factory :: ** created a Coding"
       "factory :: ** created a CodeableConcept"
       "factory :: ** the created instance has the correct data type"
       "factory :: ** adding an extension to an existing list of extensions"
       "factory :: ** create an instance with no data and add an extension later"
       "factory :: ** adding a property to an instance")
(%skip "grouped cases: the component functions (yearOf to millisecondOf, timezoneOffsetOf, dateOf, timeOf) are not built"
       "5.9_utility_functions :: ** yearOf for a full DateTime"
       "5.9_utility_functions :: ** yearOf for a DateTime string"
       "5.9_utility_functions :: ** yearOf for a DateTime with only year-month-day"
       "5.9_utility_functions :: ** yearOf for a DateTime with only year-month"
       "5.9_utility_functions :: ** yearOf for a DateTime with only year"
       "5.9_utility_functions :: ** yearOf for an empty collection"
       "5.9_utility_functions :: ** yearOf for a Time value returns empty"
       "5.9_utility_functions :: ** yearOf for an invalid input type returns empty"
       "5.9_utility_functions :: ** monthOf for a full DateTime"
       "5.9_utility_functions :: ** monthOf for a DateTime string"
       "5.9_utility_functions :: ** monthOf for a year-month Date"
       "5.9_utility_functions :: ** monthOf for a year-only Date returns empty"
       "5.9_utility_functions :: ** monthOf for a Time value returns empty"
       "5.9_utility_functions :: ** monthOf for an empty collection"
       "5.9_utility_functions :: ** monthOf for an invalid input type returns empty"
       "5.9_utility_functions :: ** dayOf for a full DateTime"
       "5.9_utility_functions :: ** dayOf for a DateTime string"
       "5.9_utility_functions :: ** dayOf for a Date with day precision"
       "5.9_utility_functions :: ** dayOf for a year-month Date returns empty"
       "5.9_utility_functions :: ** dayOf for a Time value returns empty"
       "5.9_utility_functions :: ** dayOf for an empty collection"
       "5.9_utility_functions :: ** dayOf for an invalid input type returns empty"
       "5.9_utility_functions :: ** hourOf for a full DateTime"
       "5.9_utility_functions :: ** hourOf for a DateTime string"
       "5.9_utility_functions :: ** hourOf for a Time value"
       "5.9_utility_functions :: ** hourOf for a Date returns empty"
       "5.9_utility_functions :: ** hourOf for a DateTime without time returns empty"
       "5.9_utility_functions :: ** hourOf for an empty collection"
       "5.9_utility_functions :: ** hourOf for an invalid input type returns empty"
       "5.9_utility_functions :: ** minuteOf for a full DateTime"
       "5.9_utility_functions :: ** minuteOf for a DateTime string"
       "5.9_utility_functions :: ** minuteOf for a Time value"
       "5.9_utility_functions :: ** minuteOf for a Date returns empty"
       "5.9_utility_functions :: ** minuteOf for an empty collection"
       "5.9_utility_functions :: ** minuteOf for an invalid input type returns empty"
       "5.9_utility_functions :: ** secondOf for a full DateTime"
       "5.9_utility_functions :: ** secondOf for a DateTime string"
       "5.9_utility_functions :: ** secondOf for a Time value"
       "5.9_utility_functions :: ** secondOf for a Date returns empty"
       "5.9_utility_functions :: ** secondOf for an empty collection"
       "5.9_utility_functions :: ** secondOf for an invalid input type returns empty"
       "5.9_utility_functions :: ** millisecondOf for a full DateTime"
       "5.9_utility_functions :: ** millisecondOf for a DateTime string"
       "5.9_utility_functions :: ** millisecondOf for a Time value with ms"
       "5.9_utility_functions :: ** millisecondOf for a DateTime without ms returns empty"
       "5.9_utility_functions :: ** millisecondOf for a Time without ms returns empty"
       "5.9_utility_functions :: ** millisecondOf for a Date returns empty"
       "5.9_utility_functions :: ** millisecondOf for an empty collection"
       "5.9_utility_functions :: ** millisecondOf for an invalid input type returns empty"
       "5.9_utility_functions :: ** timezoneOffsetOf for a DateTime with negative offset"
       "5.9_utility_functions :: ** timezoneOffsetOf for a DateTime string"
       "5.9_utility_functions :: ** timezoneOffsetOf for a DateTime with positive fractional offset"
       "5.9_utility_functions :: ** timezoneOffsetOf for a DateTime with UTC (Z)"
       "5.9_utility_functions :: ** timezoneOffsetOf for a DateTime with positive whole-hour offset"
       "5.9_utility_functions :: ** timezoneOffsetOf for a DateTime without timezone returns empty"
       "5.9_utility_functions :: ** timezoneOffsetOf for a Date returns empty"
       "5.9_utility_functions :: ** timezoneOffsetOf for a Time returns empty"
       "5.9_utility_functions :: ** timezoneOffsetOf for an empty collection"
       "5.9_utility_functions :: ** timezoneOffsetOf for an invalid input type returns empty"
       "5.9_utility_functions :: ** dateOf for a full DateTime"
       "5.9_utility_functions :: ** dateOf for a DateTime string"
       "5.9_utility_functions :: ** dateOf for a full DateTime positive offset"
       "5.9_utility_functions :: ** dateOf for a DateTime with no time component"
       "5.9_utility_functions :: ** dateOf for a Date returns the date unchanged"
       "5.9_utility_functions :: ** dateOf for a Time returns empty"
       "5.9_utility_functions :: ** dateOf for an empty collection"
       "5.9_utility_functions :: ** dateOf for an invalid input type returns empty"
       "5.9_utility_functions :: ** timeOf for a full DateTime"
       "5.9_utility_functions :: ** timeOf for a DateTime string"
       "5.9_utility_functions :: ** timeOf for a DateTime with hour only"
       "5.9_utility_functions :: ** timeOf for a DateTime with no time returns empty"
       "5.9_utility_functions :: ** timeOf for a Date returns empty"
       "5.9_utility_functions :: ** timeOf for a Time returns empty"
       "5.9_utility_functions :: ** timeOf for an empty collection"
       "5.9_utility_functions :: ** timeOf for an invalid input type returns empty")
(%skip "grouped cases: the aggregates sum(), min(), max() and avg() are not built"
       "7_aggregate :: sum() function calculates the sum of input collection"
       "7_aggregate :: The precision of the sum() function"
       "7_aggregate :: sum() function calculates the sum of undefined input collection"
       "7_aggregate :: sum() function calculates the sum of input collection with null elements"
       "7_aggregate :: sum() function calculates the sum of quantity values"
       "7_aggregate :: min() function returns the minimum value from the input collection"
       "7_aggregate :: min() function returns empty value for the undefined input collection"
       "7_aggregate :: min() function returns the minimum quantity from the input collection"
       "7_aggregate :: min() function for collection with nulls (1)"
       "7_aggregate :: min() function for collection with nulls (2)"
       "7_aggregate :: max() function returns the maximum value from the input collection"
       "7_aggregate :: max() function returns empty value for the undefined input collection"
       "7_aggregate :: max() function returns the maximum quantity from the input collection"
       "7_aggregate :: max() function for collection with nulls (1)"
       "7_aggregate :: max() function for collection with nulls (2)"
       "7_aggregate :: avg() function calculates the average value for the input collection"
       "7_aggregate :: avg() function calculates the average quantity for the input collection"
       "7_aggregate :: avg() function for collection with nulls (1)"
       "7_aggregate :: avg() function for collection with nulls (2)"
       "7_aggregate :: avg() function returns an empty value for the undefined input collection")
(%skip "grouped cases: getValue() is not built"
       "getValue :: collection only contains one string"
       "getValue :: collection contains array of strings"
       "getValue :: collection contains object"
       "getValue :: collection only contains an element without a value but with an extension"
       "getValue :: collection only contains an element of a non-FHIR primitive type"
       "getValue :: collection only contains one non-primitive"
       "getValue :: collection only contains one string #2"
       "getValue :: collection contains array of strings #2"
       "getValue :: collection only contains one string #3"
       "getValue :: collection contains array of strings #3"
       "getValue :: collection only contains one string #4"
       "getValue :: collection contains array of strings #4"
       "getValue :: collection only contains one string #5"
       "getValue :: collection contains array of strings #5"
       "getValue :: collection only contains an element without a value but with an extension #2"
       "getValue :: collection only contains an element of a non-FHIR primitive type #2")
(%skip "grouped cases: Integer64, the nnnL literal is outside this engine's grammar"
       "5.5_conversion :: ** Long to string"
       "5.5_conversion :: ** long integer to Quantity is not defined"
       "6.1_equality :: ** equal, different types, but same values"
       "6.1_equality :: ** equal, different types, but same values (opposite order of operands)"
       "6.1_equality :: ** equal, long integers"
       "6.1_equality :: ** not equal, long integers"
       "6.1_equality :: ** equivalence of integer and long"
       "6.1_equality :: ** non-equivalence of integer and long"
       "6.1_equality :: ** equal, different types, but same values #2"
       "6.1_equality :: ** equal, different types, but same values (opposite order of operands) #2"
       "6.1_equality :: ** equal, long integers #2"
       "6.1_equality :: ** not equal, long integers #2"
       "6.1_equality :: ** equivalence of integer and long #2"
       "6.1_equality :: ** non-equivalence of integer and long #2")
(%skip "grouped cases: strict model navigation errors where fhirpath.js answers empty"
       "3_path_selection :: Resource.id"
       "3_path_selection :: Observation.value contained in another resource (2)"
       "3_path_selection :: Getting choice type fields via children()"
       "3_path_selection :: Getting choice type fields via descendants()"
       "6.2_comparision :: Comparison using the less than operator")
(%skip "grouped cases: the spec's singleton-evaluation error where fhirpath.js answers empty"
       "5.5_conversion :: ** collection to string"
       "5.5_conversion :: ** collection to Quantity")
(%skip "grouped cases: toQuantity() takes no target-unit argument, so nothing is converted"
       "5.5_conversion :: '1 \\'wk\\''.toQuantity('days')"
       "5.5_conversion :: '1 \\'mo\\''.toQuantity('month')"
       "5.5_conversion :: '1 \\'mo\\''.toQuantity('days')"
       "5.5_conversion :: ** result UCUM unit code must be surrounded with single quotes"
       "5.5_conversion :: ** Duration to Quantity"
       "5.5_conversion :: ** UCUM units"
       "5.5_conversion :: ** UCUM special units"
       "5.5_conversion :: ** UCUM special units #2"
       "5.5_conversion :: ** UCUM special units #3"
       "5.5_conversion :: ** Invalid conversion"
       "5.5_conversion :: ** Implicit to quantity + toQuantity"
       "5.5_conversion :: ** Invalid conversion #2"
       "6.6_math :: 1 'm' * (1 year).toQuantity('seconds').toQuantity('s') = 31536000 'm.s'"
       "6.6_math :: (1 'a') / (1 year).toQuantity('seconds').toQuantity('s') = 1.0006849315068493"
       "6.6_math :: (1 year).toQuantity('seconds').toQuantity('s') / (1 'a') = 0.999315537303217"
       "6.6_math :: (1 'mo') / (1 year).toQuantity('seconds').toQuantity('s') = 0.08339041095890411"
       "6.6_math :: (1 year).toQuantity('seconds').toQuantity('s') / (1 'mo') = 11.991786447638603"
       "6.6_math :: (1 'a').toQuantity('s') + (1 year).toQuantity('seconds') = 63093600 's'"
       "6.6_math :: (1 year).toQuantity('seconds') + (1 'a').toQuantity('s') = 63093600 seconds"
       "6.6_math :: (1 'a').toQuantity('s') - (1 year).toQuantity('seconds') = 21600 's'"
       "6.6_math :: (1 year).toQuantity('seconds') - (1 'a').toQuantity('s') = -21600 seconds"
       "fhir-quantity :: Literal UCUM year to calendar year remains unsupported"
       "fhir-quantity :: Literal calendar year to UCUM year remains unsupported"
       "fhir-quantity :: Literal UCUM year to calendar month remains unsupported"
       "fhir-quantity :: Literal calendar year to UCUM month remains unsupported"
       "fhir-quantity :: Literal calendar days to UCUM month remains unsupported"
       "fhir-quantity :: Quoted calendar year is not treated as UCUM"
       "fhir-quantity :: Quoted calendar month is not treated as UCUM"
       "fhir-quantity :: Quoted calendar day is not treated as UCUM"
       "fhir-quantity :: Quoted calendar hour is not treated as UCUM")
(%skip "grouped cases: a number is not compared with a quantity; fhirpath.js takes the number for a quantity of the unit 1"
       "6.2_comparision :: 2 > 1 'kg'"
       "6.2_comparision :: 1 < 2 'kg'"
       "6.1_equality :: 9 = 9 '1'"
       "6.1_equality :: 9 = 9 'kg.kg-1'"
       "6.1_equality :: 2 '1' = 2"
       "6.1_equality :: 2 's.s-1' = 2"
       "6.2_comparision :: 2 '1' > 1"
       "6.2_comparision :: 2 > 1 '1'"
       "6.2_comparision :: b > 1 '1'"
       "6.2_comparision :: 2 > 1 'kg.kg-1'"
       "6.2_comparision :: 2 'kg.kg-1' > 1"
       "6.2_comparision :: b > 1 'kg'"
       "6.2_comparision :: 1 '1' < 2"
       "6.2_comparision :: 1 < 2 '1'"
       "6.2_comparision :: a < 2 '1'"
       "6.2_comparision :: 1 < 2 'kg.kg-1'"
       "6.2_comparision :: 1 'kg.kg-1' < 2"
       "6.2_comparision :: a < 2 'kg'")
(%skip "grouped cases, not analysed: equivalence of strings (case and white space)"
       "6.1_equality :: ** should normalize Unicode whitespace characters during equivalence"
       "6.1_equality :: ** should not collapse repeated whitespace"
       "6.1_equality :: ** should not trim trailing spaces during equivalence"
       "6.1_equality :: ** should not trim trailing tab during equivalence"
       "6.1_equality :: ** should not trim trailing newline during equivalence"
       "6.1_equality :: * For complex types, equivalence requires all child properties to be equivalent, recursively."
       "6.1_equality :: ** equivalence for null values"
       "6.1_equality :: ** non-equivalence for null values"
       "6.1_equality :: ** should invert repeated-space non-equivalence explicitly"
       "6.1_equality :: ** should not trim trailing spaces during not-equivalence"
       "6.1_equality :: ** should not trim trailing tab during not-equivalence"
       "6.1_equality :: ** should not trim trailing newline during not-equivalence")
(%skip "grouped cases, not analysed: equivalence of decimals at the lesser precision"
       "6.1_equality :: 1.100 ~ 1.101"
       "6.1_equality :: 1.1 ~ 1.0"
       "6.1_equality :: 1.1 ~ 1.00"
       "6.1_equality :: 1.10 ~ 1.00"
       "6.1_equality :: 0.00000011 ~ 0.00000010")
(%skip "grouped cases, not analysed: equality, equivalence and ordering of quantities across units (calendar against UCUM, Cel against [degF], g against mg)"
       "6.1_equality :: 1 'mo' = 30 days"
       "6.1_equality :: 1 month = 30 days"
       "6.1_equality :: 30 days ~ 1 'mo'"
       "6.1_equality :: 23 'Cel' ~ 73.4 '[degF]'"
       "6.1_equality :: 73.4 '[degF]' ~ 23 'Cel'"
       "6.1_equality :: 0 'Cel' ~ 273.15 'K'"
       "6.1_equality :: 4 'g' !~ 4040 'mg'"
       "6.1_equality :: 4040 'mg' !~ 4 'g'"
       "6.1_equality :: 4040 'mg' !~ 4.0409 'g'"
       "6.1_equality :: 4040 'mg' !~ 4.041 'g'"
       "6.2_comparision :: 1 'a' > 1 day"
       "6.2_comparision :: 1 year > 12 months"
       "6.2_comparision :: 1 year < 12 months"
       "6.2_comparision :: 1 year > 11 months"
       "6.2_comparision :: 23 months < 2 years"
       "6.2_comparision :: 23 'Cel' > 72 '[degF]'"
       "6.2_comparision :: 23 'Cel' < 72 '[degF]'"
       "6.2_comparision :: 0 'Cel' >= 273.15 'K'"
       "6.2_comparision :: 0 'Cel' <= 273.15 'K'")
(%skip "grouped cases, not analysed: sums and differences of quantities with different units (result unit, calendar against UCUM)"
       "6.6_math :: 1 'a' + 1 year"
       "6.6_math :: 1 'a' + 1 second"
       "6.6_math :: 1 year + 1 'a'"
       "6.6_math :: 1 seconds + 1 'a'"
       "6.6_math :: 7 days + 12 hours"
       "6.6_math :: 7 'd' + 12 'h'"
       "6.6_math :: 1 year + 6 months"
       "6.6_math :: 1 'a' + 6 'mo'"
       "6.6_math :: 1 'a' - 1 year"
       "6.6_math :: 1 'a' - 1 second"
       "6.6_math :: 1 year - 1 'a'"
       "6.6_math :: 1 second - 1 'a'")
(%skip "grouped cases, not analysed: date and time arithmetic (carry into a coarser component, end of month, time of day, a string date from a resource)"
       "6.6_math :: @2016 + 365 days"
       "6.6_math :: @2016 - 365 days"
       "6.6_math :: @2016-01 + 30 days"
       "6.6_math :: @2016-01 + 30 'd'"
       "6.6_math :: @2018-02-18T12:23:45-05:00 + 2 years"
       "6.6_math :: @2016-02-29 + 1 year"
       "6.6_math :: 1 year + @2016-02-29"
       "6.6_math :: @2016-01-31 + 1 month"
       "6.6_math :: @2016-01-31 + 1 month + 1 day"
       "6.6_math :: @2016-01-01 + 24 hours"
       "6.6_math :: @2016-01-01 + 47 hours"
       "6.6_math :: @2018-02-18T12 + 60 minutes = @2018-02-18T13"
       "6.6_math :: @2018-02-18T12:00 + 60 seconds = @2018-02-18T12:01"
       "6.6_math :: @T09:45 + 120 seconds = @T09:47"
       "6.6_math :: @T23:59 + 60000 milliseconds = @T00:00"
       "6.6_math :: @T23:59:23 + 1.5 seconds = @T23:59:24.500"
       "6.6_math :: @T23:59:23 + 1.5 's' = @T23:59:24.500"
       "6.6_math :: @T23:59:23 - 1.5 's' = @T23:59:21.500"
       "6.6_math :: Normalize leap second to :59"
       "6.6_math :: @2016-02-29 + 1.5 year"
       "6.6_math :: @2011-01-10 + 1 year + 6 months = @2011-01-10 + (1 year + 6 months)"
       "6.6_math :: Patient.birthDate - 1 day = @1974-12-24"
       "6.6_math :: Patient.birthDate + 1 day = @1974-12-26")
(%skip "grouped cases, not analysed: a FHIR Quantity from a resource in arithmetic and comparison with calendar units"
       "fhir-quantity :: (2).toQuantity() = %n"
       "fhir-quantity :: %n = (2).toQuantity()"
       "fhir-quantity :: After converting 'a' to year it is equal to year"
       "fhir-quantity :: Error when a comparator is present and there is a need to convert"
       "fhir-quantity :: toQuantity with UCUM unit keeps UCUM semantics for FHIR quantity values"
       "fhir-quantity :: FHIR quantity remains equal to calendar duration in equality"
       "fhir-quantity :: FHIR quantity in quantity arithmetic keeps calendar duration year"
       "fhir-quantity :: toQuantity supports mapped calendar year for FHIR-origin quantity"
       "fhir-quantity :: toQuantity supports original UCUM year code for FHIR-origin quantity"
       "fhir-quantity :: toQuantity converts mapped year to calendar month for FHIR-origin quantity"
       "fhir-quantity :: toQuantity converts mapped year to UCUM month code for FHIR-origin quantity"
       "fhir-quantity :: FHIR quantity divided by a number keeps date arithmetic behavior"
       "fhir-quantity :: FHIR quantity divided by a quantity with the unit of measure '1' keeps date arithmetic behavior"
       "fhir-quantity :: FHIR quantity divided by a quantity with the unit of measure '1' keeps date arithmetic behavior #2"
       "fhir-quantity :: FHIR quantity can be used in date arithmetic"
       "fhir-quantity :: FHIR quantity multiplied by a number keeps date arithmetic behavior"
       "fhir-quantity :: FHIR quantity multiplied by a number keeps date arithmetic behavior (reverse order)"
       "fhir-quantity :: FHIR quantity multiplied by a quantity with the unit of measure '1' keeps date arithmetic behavior (1)"
       "fhir-quantity :: FHIR quantity multiplied by a quantity with the unit of measure '1' keeps date arithmetic behavior (reverse order) (1)"
       "fhir-quantity :: FHIR quantity multiplied by a quantity with the unit of measure '1' keeps date arithmetic behavior (2)"
       "fhir-quantity :: FHIR quantity multiplied by a quantity with the unit of measure '1' keeps date arithmetic behavior (3)"
       "fhir-quantity :: FHIR quantity multiplied by a quantity with the unit of measure '1' keeps date arithmetic behavior (reverse order) (2)"
       "fhir-quantity :: FHIR quantity multiplied by a quantity with the unit of measure '1' keeps date arithmetic behavior (reverse order) (2) #2"
       "fhir-quantity :: Number multiplied by FHIR quantity keeps date arithmetic behavior")
(%skip "grouped cases, not analysed: id and extension of a primitive value"
       "extensions :: ** id for primitive type"
       "extensions :: ** expression with extension for primitive type 2"
       "extensions :: ** expression with extension for primitive type 3"
       "extensions :: ** expression with extension() for primitive type (without using FHIR model data) when only extension is present"
       "extensions :: ** expression with extension() for primitive type (using FHIR model data) when only extension is present"
       "extensions :: ** type of a primitive type \"id\" (using R4 model data)"
       "extensions :: ** type of a primitive type \"id\" (using DSTU2 model data)"
       "extensions :: ** expression with extension() when the list of values doesn't exists but the list of extensions does"
       "extensions :: ** value of extension of extension (using FHIR model data)"
       "extensions :: ** id of extension of extension")
(%skip "grouped cases, not analysed: comparable()"
       "6.2_comparision :: 1 year.comparable(1 second)"
       "6.2_comparision :: 1 'a'.comparable(1 seconds)"
       "6.2_comparision :: Observation.value.comparable(2 years)"
       "6.2_comparision :: Observation.value.comparable(1 year)"
       "6.2_comparision :: i.comparable(2 years)"
       "6.2_comparision :: 1.comparable(2)"
       "6.2_comparision :: 1 '1'.comparable(2)"
       "6.2_comparision :: 1.comparable(2 '1')"
       "6.2_comparision :: 1 'kg.kg-1'.comparable(2)"
       "6.2_comparision :: 1.comparable(2 'kg.kg-1')")
(%skip "grouped cases, not analysed: hasValue() of a quantity and of xhtml"
       "hasValue :: Quantity is not a primitive type"
       "hasValue :: xhtml is not a primitive type")
(%skip "grouped cases, not analysed: single cases (choice element without a model, time zone equality, timeOfDay(), %context, a null variable, a mixed-unit aggregate, equality of two bundle entries)"
       "3_path_selection :: Observation.value without a model"
       "5.9_utility_functions :: ** should return the same time as timeOfDay()"
       "5.9_utility_functions :: ** should return the full time"
       "6.1_equality :: DateTime literal compared with same DateTime (hour, tz different)"
       "6.1_equality :: DateTime literal compared with different precision DateTime (hour, tz diff)"
       "6.1_equality :: ** should take into account extension for primitives"
       "6.2_comparision :: Raise error on type comparison with Time"
       "7_aggregate :: aggregate() function with incompatible quantity values"
       "8_variables :: %context #2"
       "8_variables :: Null variable")

(defun %rational (value)
  (cond ((integerp value) value)
        ((fhirpath:fp-decimal-p value) (fhirpath:fp-decimal-value value))
        ((floatp value) (rationalize value))
        ((rationalp value) value)))

(defun %numbers-equal (actual expected)
  (or (= actual expected)
      ;; fhirpath.js results carry that engine's binary rounding
      (< (abs (- actual expected))
         (* 1/1000000000000 (max 1 (abs expected))))))

(defun %rendered (item)
  (first (ignore-errors (fhirpath::convert-string (list item)))))

(defun %deep-equal (actual expected)
  (cond ((and (hash-table-p actual) (hash-table-p expected))
         (and (= (hash-table-count actual) (hash-table-count expected))
              (loop for key being the hash-keys of actual
                      using (hash-value value)
                    always (multiple-value-bind (other presentp)
                               (gethash key expected)
                             (and presentp (%deep-equal value other))))))
        ((and (vectorp actual) (vectorp expected)
              (not (stringp actual)) (not (stringp expected)))
         (and (= (length actual) (length expected))
              (every #'%deep-equal actual expected)))
        ((and (%rational actual) (%rational expected))
         (%numbers-equal (%rational actual) (%rational expected)))
        (t (equal actual expected))))

(defun %item-equal (actual expected)
  (cond
    ;; booleans compare by identity — NIL is false, never a number
    ((or (eq expected t) (null expected) (eq actual t) (null actual))
     (eq actual expected))
    ((and (%rational actual) (%rational expected))
     (%numbers-equal (%rational actual) (%rational expected)))
    ((and (stringp expected) (not (stringp actual)))
     (let ((rendered (%rendered actual)))
       (or (and rendered (string= rendered expected))
           ;; a Time renders with its grammatical @T prefix here and
           ;; without it in fhirpath.js
           (and rendered (fhirpath:temporal-p actual)
                (eq (fhirpath:temporal-kind actual) :time)
                (string= rendered (concatenate 'string "T" expected)))
           ;; the battery renders quantities both quoted and bare
           (and (fhirpath:quantity-p actual)
                (string= expected
                         (format nil "~A ~A"
                                 (or (%rendered
                                      (let ((v (fhirpath:quantity-value actual)))
                                        (if (integerp v)
                                            v
                                            (fhirpath::make-fp-decimal v))))
                                     "")
                                 (fhirpath:quantity-unit actual)))))))
    ((and (fhirpath:quantity-p actual) (hash-table-p expected))
     (let ((value (gethash "value" expected))
           (unit (or (gethash "unit" expected) (gethash "code" expected))))
       (and value
            (%numbers-equal (%rational (fhirpath:quantity-value actual))
                            (%rational value))
            (or (null unit)
                (string= unit (fhirpath:quantity-unit actual))))))
    (t (%deep-equal actual expected))))

(defun %results-equal (actual expected)
  (and (= (length actual) (length expected))
       (every #'%item-equal actual expected)))

(defun %case-key (file-name test seen)
  (let* ((base (format nil "~A :: ~A" file-name
                       (or (gethash "desc" test) (gethash "expression" test))))
         (count (incf (gethash base seen 0))))
    (if (= count 1) base (format nil "~A #~D" base count))))

(defun %input (test subject resources)
  (let ((file (gethash "inputfile" test)))
    (if file
        (or (gethash file resources)
            (setf (gethash file resources)
                  (jaysimd:parse
                   (uiop:read-file-string
                    (merge-pathnames (format nil "resources/~A" file)
                                     (%cases-dir))))))
        subject)))

(defun %vars (test)
  (let ((table (make-hash-table :test #'equal))
        (variables (gethash "variables" test)))
    (when (hash-table-p variables)
      (loop for key being the hash-keys of variables using (hash-value value)
            do (setf (gethash key table)
                     (if (and (vectorp value) (not (stringp value)))
                         (coerce value 'list)
                         (list value)))))
    table))

(defun %evaluate (test input)
  (handler-case
      (fhirpath:evaluate
       (fhirpath:parse (gethash "expression" test))
       (fhirpath:make-environment
        :resource input
        :vars (%vars test)
        ;; only the R4 model ships with this engine; model-less cases
        ;; evaluate model-less, as fhirpath.js does without a model
        :model (when (equal (gethash "model" test) "r4")
                 (fhirpath:r4-model))))
    (error (condition) (values :error (princ-to-string condition)))))

(defun %cases (tests)
  (loop for test across tests
        for groups = (and (hash-table-p test)
                          (loop for key being the hash-keys of test
                                  using (hash-value members)
                                when (and (eql 0 (search "group" key))
                                          (vectorp members)
                                          (not (stringp members)))
                                  collect members))
        if groups append (mapcan #'%cases groups)
        else collect test))

(defun run-suite (&key (stream *standard-output*) report)
  (let ((resources (make-hash-table :test #'equal))
        (visited (make-hash-table :test #'equal))
        (passed 0) (failed 0) (skipped 0) (skip-passes 0)
        (failing '()) (skip-passing '()))
    (dolist (case-file (sort (directory (merge-pathnames "*.json" (%cases-dir)))
                             #'string< :key #'pathname-name))
      (let* ((document (jaysimd:parse (uiop:read-file-string case-file)))
             (name (pathname-name case-file))
             (seen (make-hash-table :test #'equal))
             (subject (gethash "subject" document)))
        (loop for test in (%cases (or (gethash "tests" document) #()))
              for expression = (gethash "expression" test)
              when (and (stringp expression)
                        (not (eq t (gethash "disable" test))))
                do (multiple-value-bind (outcome detail)
                       (%evaluate test (%input test subject resources))
                     (let* ((key (%case-key name test seen))
                            (skip (gethash key *skips*))
                            (expected (gethash "result" test))
                            (ok (if (eq t (gethash "error" test))
                                    (eq outcome :error)
                                    (and (not (eq outcome :error))
                                         (%results-equal
                                          outcome
                                          (coerce (or expected #()) 'list))))))
                       (setf (gethash key visited) t)
                       (cond ((and skip ok)
                              (incf skip-passes)
                              (push key skip-passing))
                             (skip (incf skipped))
                             (ok (incf passed))
                             (t (incf failed)
                                (push key failing)
                                (when report
                                  (format stream
                                          "~&FAIL ~A~%  expr: ~S~%  want: ~S~
                                           ~@[ (error)~*~]~%  got:  ~S~@[ ~A~]~%"
                                          key expression
                                          (and expected (coerce expected 'list))
                                          (eq t (gethash "error" test))
                                          outcome detail)))))))))
    (setf failing (nreverse failing) skip-passing (nreverse skip-passing))
    (when stream
      (format stream "~&fhirpath.js battery: ~D pass, ~D fail, ~D skipped, ~
~D unexpected passes among the skips, of ~D~%"
              passed failed skipped skip-passes
              (+ passed failed skipped skip-passes))
      (dolist (key skip-passing)
        (format stream "~&SKIP-PASS ~A~%" key)))
    (when (plusp failed)
      (error "fhirpath.js battery: ~D unexpected failure~:P:~{~%  ~A~}"
             failed failing))
    (when (plusp skip-passes)
      (error "fhirpath.js battery: ~D skipped case~:P now passes:~{~%  ~A~}"
             skip-passes skip-passing))
    ;; a skip key no case answers to is dead weight the two-sided
    ;; discipline cannot see — a renamed or removed fixture case
    (let ((stale (loop for key being the hash-keys of *skips*
                       unless (gethash key visited) collect key)))
      (when stale
        (error "fhirpath.js battery: ~D stale skip key~:P, no case ~
answers to:~{~%  ~A~}"
               (length stale) stale)))
    (values passed failed skipped skip-passes failing)))
