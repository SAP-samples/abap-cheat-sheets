<a name="top"></a>

# Internal Tables

- [Internal Tables](#internal-tables)
  - [Introduction](#introduction)
    - [Basic Properties of Internal Tables](#basic-properties-of-internal-tables)
    - [Table Keys (Primary, Secondary, Standard, Empty) and Table Indexes](#table-keys-primary-secondary-standard-empty-and-table-indexes)
  - [Creating Internal Tables and Types](#creating-internal-tables-and-types)
    - [Specifying Keys in Internal Table Declarations](#specifying-keys-in-internal-table-declarations)
    - [Internal Tables Based on Locally Created Line/Table Types](#internal-tables-based-on-locally-created-linetable-types)
    - [Overview of Line and Table Type Options with Internal Tables](#overview-of-line-and-table-type-options-with-internal-tables)
    - [Creating Internal Tables By Inline Declaration](#creating-internal-tables-by-inline-declaration)
  - [Populating Internal Tables](#populating-internal-tables)
    - [Copying Internal Tables](#copying-internal-tables)
    - [Using INSERT and APPEND Statements to Populate Internal Tables](#using-insert-and-append-statements-to-populate-internal-tables)
    - [Creating and Populating Internal Tables Using Constructor Expressions](#creating-and-populating-internal-tables-using-constructor-expressions)
      - [VALUE Operator](#value-operator)
      - [CORRESPONDING Operator and MOVE-CORRESPONDING Statements](#corresponding-operator-and-move-corresponding-statements)
      - [FILTER Operator](#filter-operator)
      - [NEW Operator](#new-operator)
    - [Example: Exploring Populating Internal Tables](#example-exploring-populating-internal-tables)
  - [Reading Single Lines from Internal Tables](#reading-single-lines-from-internal-tables)
    - [Determining the Target Area when Reading Single Lines in READ TABLE Statements](#determining-the-target-area-when-reading-single-lines-in-read-table-statements)
    - [Reading Single Lines by Index](#reading-single-lines-by-index)
    - [Reading Single Lines Using Table Keys](#reading-single-lines-using-table-keys)
    - [Reading Single Lines Using a Free Key](#reading-single-lines-using-a-free-key)
    - [Examples of Addressing Individual Components of Read Lines](#examples-of-addressing-individual-components-of-read-lines)
    - [Excursions with READ TABLE Statements](#excursions-with-read-table-statements)
      - [System Field Setting in READ TABLE Statements](#system-field-setting-in-read-table-statements)
      - [Specifying a WHERE Condition in READ TABLE Statements](#specifying-a-where-condition-in-read-table-statements)
      - [COMPARING and TRANSPORTING Additions: Comparing Fields and Specifying Fields for Transport](#comparing-and-transporting-additions-comparing-fields-and-specifying-fields-for-transport)
      - [CASTING and ELSE UNASSIGN Additions when Specifying Field Symbols as Target Areas](#casting-and-else-unassign-additions-when-specifying-field-symbols-as-target-areas)
      - [BINARY SEARCH Addition: Optimized Read Access When Specifying Free Keys](#binary-search-addition-optimized-read-access-when-specifying-free-keys)
    - [Exploring READ TABLE Statements and Table Expressions](#exploring-read-table-statements-and-table-expressions)
  - [Accessing Single Table Lines via Table Expressions](#accessing-single-table-lines-via-table-expressions)
  - [Processing Multiple Internal Table Lines Sequentially](#processing-multiple-internal-table-lines-sequentially)
    - [Restricting the Area of a Table to Be Looped Over](#restricting-the-area-of-a-table-to-be-looped-over)
    - [Defining the Step Size and the Direction of Loop Passes](#defining-the-step-size-and-the-direction-of-loop-passes)
    - [Iteration Expressions](#iteration-expressions)
    - [Interrupting and Exiting Loops](#interrupting-and-exiting-loops)
    - [Inserting and Deleting Lines in Internal Tables in Loops](#inserting-and-deleting-lines-in-internal-tables-in-loops)
  - [Modifying Internal Table Content](#modifying-internal-table-content)
  - [Deleting Internal Table Content](#deleting-internal-table-content)
    - [Deleting Duplicate Lines](#deleting-duplicate-lines)
    - [Deleting Adjacent Duplicate Lines](#deleting-adjacent-duplicate-lines)
    - [Deleting the Entire Internal Table Content](#deleting-the-entire-internal-table-content)
  - [Sorting Internal Tables](#sorting-internal-tables)
  - [Grouping Internal Tables](#grouping-internal-tables)
  - [Collecting Values](#collecting-values)
  - [Getting Information about Internal Tables, Table Lines, Table Types](#getting-information-about-internal-tables-table-lines-table-types)
    - [Checking the Existence of a Line in an Internal Table](#checking-the-existence-of-a-line-in-an-internal-table)
    - [Checking the Index of a Line in an Internal Table](#checking-the-index-of-a-line-in-an-internal-table)
    - [Checking How Many Lines Exist in an Internal Table](#checking-how-many-lines-exist-in-an-internal-table)
    - [Getting Table (Type) Information at Runtime](#getting-table-type-information-at-runtime)
  - [Operations with Internal Tables Using ABAP SQL SELECT Statements](#operations-with-internal-tables-using-abap-sql-select-statements)
    - [Internal Tables as Target Data Objects in SELECT Queries](#internal-tables-as-target-data-objects-in-select-queries)
    - [SELECT Queries with Internal Tables as Data Sources](#select-queries-with-internal-tables-as-data-sources)
      - [Restrictions Regarding Internal Tables as Data Sources in ABAP SQL SELECT Statements](#restrictions-regarding-internal-tables-as-data-sources-in-abap-sql-select-statements)
      - [Excursion: Joining/Merging Internal Tables into Internal Tables](#excursion-joiningmerging-internal-tables-into-internal-tables)
  - [Excursions](#excursions)
    - [Secondary Table Keys](#secondary-table-keys)
      - [Secondary Table Keys in a Nutshell](#secondary-table-keys-in-a-nutshell)
      - [Declaration Options](#declaration-options)
      - [Using Secondary Table Keys in Internal Table Processing Statements](#using-secondary-table-keys-in-internal-table-processing-statements)
      - [Update Behavior and Performance](#update-behavior-and-performance)
      - [Improving Read Performance with Secondary Table Keys](#improving-read-performance-with-secondary-table-keys)
      - [Table Type Definitions Using WITH\[OUT\] FURTHER SECONDARY KEYS](#table-type-definitions-using-without-further-secondary-keys)
    - [Exploring Read Access Performance with Internal Tables](#exploring-read-access-performance-with-internal-tables)
    - [Generic Table Types with Formal Parameters of Methods and Field Symbols](#generic-table-types-with-formal-parameters-of-methods-and-field-symbols)
    - [Searching and Replacing Substrings in Internal Tables with Character-Like Data Types](#searching-and-replacing-substrings-in-internal-tables-with-character-like-data-types)
    - [Ranges Tables](#ranges-tables)
    - [Comparing Content of Compatible Internal Tables](#comparing-content-of-compatible-internal-tables)
    - [BDEF Derived Types (ABAP EML)](#bdef-derived-types-abap-eml)
    - [Creating Internal Tables Dynamically](#creating-internal-tables-dynamically)
    - [System Field sy-tabix](#system-field-sy-tabix)
    - [STEP Addition](#step-addition)
    - [Empty Standard Table Key](#empty-standard-table-key)
  - [More Information](#more-information)
  - [Executable Example](#executable-example)


## Introduction

Internal Tables ...

- are tables that temporarily store variable data (i.e. any number of table lines of a fixed structure) in the working memory in ABAP.
- are [dynamic data objects](https://help.sap.com/docs/abap-cloud/abap-keyword/dynamic-data-object), i.e. all properties apart from the memory consumption are determined statically by the [data type](https://help.sap.com/docs/abap-cloud/abap-keyword/data-type).
- consist of a variable sequence of lines of the same data type. 
- have a [table type](https://help.sap.com/docs/abap-cloud/abap-keyword/table-type) as its data type (it is a [complex data type](https://help.sap.com/docs/abap-cloud/abap-keyword/complex-data-type)), which defines the following properties: 
  - [line type](https://help.sap.com/docs/abap-cloud/abap-keyword/line-type)
  - [table category](https://help.sap.com/docs/abap-cloud/abap-keyword/table-category)
  - [table key](https://help.sap.com/docs/abap-cloud/abap-keyword/table-key)
- are used when a variable data set of a random data type needs to be processed in a structured way, for example, storing and processing [database table](https://help.sap.com/docs/abap-cloud/abap-keyword/database-table) content within an [ABAP program](https://help.sap.com/docs/abap-cloud/abap-keyword/abap-program).
- allow access to individual table lines via a [table index](https://help.sap.com/docs/abap-cloud/abap-keyword/table-index) or a [table key](https://help.sap.com/docs/abap-cloud/abap-keyword/table-key).

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Basic Properties of Internal Tables

<details>
  <summary>🟢 Click to expand for more details</summary>
  <!-- -->

**Line Type**

- Defines how each line of the internal table is set up, i. e. it describes what columns the table has.
- It can be any ABAP data type, e.g. an [elementary](https://help.sap.com/docs/abap-cloud/abap-keyword/elementary-data-type) or complex data type as well as a [reference type](https://help.sap.com/docs/abap-cloud/abap-keyword/reference-type).
- In most cases, the line type is [structured](https://help.sap.com/docs/abap-cloud/abap-keyword/structured-type). In this case, the individual components of a line are also referred to as the columns of the internal table.
- In a simple case, the line consists of a [flat structure](https://help.sap.com/docs/abap-cloud/abap-keyword/flat-structure) with elementary data objects; however, it can also be a [deep structure](https://help.sap.com/docs/abap-cloud/abap-keyword/deep-structure) whose components can be structures themselves or even internal tables.

**Table Category**

- Defines how internal tables are managed and stored internally, and how to access individual table entries.
- Why is it relevant? The use of a suitable table category should meet your requirements, i.e. if the internal tables are large, the different categories can have significant performance differences when accessing table content.
- Note: There are two ways to access internal tables:
   - Access by table index: A line of an internal table is accessed by its line number. This kind of access is the fastest way to access table lines.
   - Access by table key: A line of an internal table is accessed by searching for specific values in specific columns. Note: The columns in which you search can be key columns, but they can also be non-key columns.


| Category | Internally managed by | Access | Primary table key | When to use | Hints |
|---|---|---|---|---|---|
|`STANDARD`|Primary table index (that's why these tables are called [index tables](https://help.sap.com/docs/abap-cloud/abap-keyword/index-table))|<ul><li>Table index</li><li>Table key</li></ul>|<ul><li>Always non-unique, i.e. duplicate entries are always allowed</li><li>Definition of an empty key is possible if the key is not relevant(`WITH EMPTY KEY`)</li></ul>|<ul><li>If you primarily access the table content for sequential processing or via the table index.</li><li>Response time for accessing the table using the primary key: This kind of table access is optimized only for sorted and hashed tables. For standard tables, primary key access uses a linear search across all lines. That means that large standard tables (more than 100 lines) are not ideal if the you primarily access the table using the table key.</li></ul>|<ul><li>There is no particular sort order, but the tables can be sorted using `SORT`.</li><li>Populating this kind of table: Lines are either appended at the end of the table or inserted at a specific position.</li><li>[Secondary table keys](https://help.sap.com/docs/abap-cloud/abap-keyword/secondary-table-key) can be defined to make key access to standard tables more efficient.</li><li>Standard and sorted tables have the least [administration costs (F1 docu for standard ABAP)](https://help.sap.com/doc/abapdocu_latest_index_htm/latest/en-US/abenadmin_costs_dyn_mem_obj_guidl.html).</li></ul>|
|`SORTED`|Primary table index (that's why these tables are called [index tables](https://help.sap.com/docs/abap-cloud/abap-keyword/index-table))|<ul><li>Table index</li><li>Table key</li></ul>|<ul><li>Non-unique</li><li>Unique</li><br>... used to sort the table in ascending order.</ul>|<ul><li>Enables an optimized access to table content using table key and index.</li><li>If access via table key is the main access method, but no unique key can be defined.</li></ul>|<ul><li>Sorting is done automatically when lines are inserted or deleted. As a consequence, the table index must usually be reorganized. </li><li>The response time for accessing the table using the primary key depends logarithmically on the number of table entries, since a binary search is used.</li><li>Standard and sorted tables have the least administration costs.</li></ul>|
|`HASHED`|Hash algorithm |<ul><li>Table key</li><li>[Secondary table index](https://help.sap.com/docs/abap-cloud/abap-keyword/secondary-table-index)</li></ul>|Always unique|<ul><li>For large internal tables.</li><li>Optimized for key access. Access to table content via table key is the main access method and a unique key can be defined.</li></ul>|<ul><li>The response time for primary key access is constant and independent of the number of entries in the table.</li><li>Hashed tables have the highest administration costs.</li></ul>|



**Key Attributes** 

- There are two types of table keys: a [primary table key](https://help.sap.com/docs/abap-cloud/abap-keyword/primary-table-key) and [secondary table keys](https://help.sap.com/docs/abap-cloud/abap-keyword/secondary-table-key).
- Table keys ...
  - are intended to provide an optimized access to the content of internal tables.
  - are either unique or non-unique, i.e. more than one line with the same key (duplicates) can exist in the internal table or not. Regarding the primary table key, the definition depends on the table category. For the secondary table key, the definition depends on the key type. For standard tables, the primary table key can also be defined as empty, i.e. it does not contain any key columns. Note that for standard tables, an optimized access is only possible with secondary table keys.
 - Type of keys:  
   - Sorted keys: 
     - Are either the primary table keys of sorted tables or the secondary table keys of any table.
     - Are managed internally by a table index. In the case of sorted tables, this is the primary table index. In the case of secondary table keys, a secondary table index is added.
     - Access via sorted keys means an optimized binary search.
   - Hashed keys:
     - Are either the primary table key of hashed tables or secondary table keys of any table.
     - Internally managed by a hash algorithm. 
     - There is no table index for a hashed key. 

**Further information**
- [Internal Tables - Overview](https://help.sap.com/docs/abap-cloud/abap-keyword/internal-tables)
- [Programming guidelines: Internal Tables (F1 docu for standard ABAP)](https://help.sap.com/doc/abapdocu_latest_index_htm/latest/en-US/abenadmin_costs_dyn_mem_obj_guidl.html)
</details>

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Table Keys (Primary, Secondary, Standard, Empty) and Table Indexes

<details>
  <summary>🟢 Click to expand for more details</summary>
  <!-- -->

**Primary table key**

- Each internal table has a primary table key.
- Can be either a self-defined key or the [standard key](https://help.sap.com/docs/abap-cloud/abap-keyword/standard-key).
- The primary table key is ...
  - sorted for sorted tables. 
  - hashed for hashed tables.
- Note that the key fields in sorted and hashed tables are read-only. This is not valid for standard tables.
- The specification of the primary key can be omitted only for standard tables. The primary table key is then automatically defined as a non-unique standard key.
- The primary table key has the predefined name `primary_key`, by which it can also be addressed explicitly. However, its use is optional, and it is usually not necessary to specify it explicitly. You can also specify an alias name for the primary key. 
- When accessing internal tables using the table key, the primary key is always used implicitly in processing statements if no secondary key is specified. Note that the primary table key must be specified in table expressions if the primary key is to be used explicitly.

> [!NOTE]  
> The key can consist of individual key fields or the entire line of the internal table. In this case, the pseudo component `table_line` can be used to denote the primary table key. For non-structured line types, this is the only way to define the key.

**Standard key**
- The [standard key](https://help.sap.com/docs/abap-cloud/abap-keyword/standard-key) is a special primary table key.
- It can be declared either explicitly or implicitly.
- Standard key of an internal table with a ...
   - structured line type: The primary table key consists of all fields with character-like and byte-like data types.
   - non-structured/elementary line type: The entire table line is the key (`table_line`).
- An internal table with no explicit key specification implicitly has the standard table key as the primary table key.
- Why respecting standard keys is important:
  - Sorting of a table can produce unexpected results.
  - Since the standard key can consist of many fields, it affects the performance when accessing the internal table via the keys.
  - The key fields of the primary table key of sorted and hashed tables are always read-only, i.e. using the standard key with these table categories and then (unintentionally) modifying fields can cause unexpected runtime errors.
  - Specifying keys explicitly has the advantage of making the code more readable and preventing the standard key from being set by mistake.

**Empty key**
- The primary table key of a standard table can be empty, i.e. it does not contain any key fields.
- An empty key is not possible for sorted and hashed tables.
- When used: 
  - When the definition of a table key is not important.
  - To explicitly state that a table key is not required, instead of specifying no key definition. Otherwise, the standard key is used, which can lead to unexpected results as mentioned above.
- Declaration:
    -   Explicit declaration using the addition `EMPTY KEY`.
    -   Implicit declaration when using the standard key if a structured
        line type does not contain non-numeric elementary components or
        if an unstructured line type is tabular. See an excursion regarding this aspect [here](#empty-standard-table-key).
    - Note: When using an [inline declaration](https://help.sap.com/docs/abap-cloud/abap-keyword/inline-declaration) such as `... INTO TABLE @DATA(itab) ...` in `SELECT` statements, the resulting table is a standard table and has an empty key.


> [!NOTE]  
> Primary table index
> - Index tables, such as sorted and standard tables, have a primary table index. 
> - Each table line receives a unique line number from the primary table index. 
> - The index updates each time a line is added or removed. 

**Secondary table keys**

- Secondary table keys ...
  - are optional for all table categories.
  - can be unique/non-unique sorted keys or unique hash keys.
  - have a self-defined name. An alias name can also be specified.
- A [secondary table index](https://help.sap.com/docs/abap-cloud/abap-keyword/secondary-table-index) is created internally for each sorted secondary key. This allows index access to hashed tables via the secondary table key. In this case, `sy-tabix` is set.
- When accessing internal tables using the secondary table key, the key name (or the alias if specified) must be specified. They are not selected automatically. If no secondary key is specified in a processing statement, the primary key or primary table index is always used. If you want to make use of this key in ABAP statements, for example, `READ`, `LOOP AT` or `MODIFY` statements, you must specify the key explicitly using the appropriate additions, for example, `WITH ... KEY ... COMPONENTS` or `USING KEY`.
- The table access using secondary table keys is always optimized.
- Use cases:
  - To enable different key accesses for an internal table
  - To enable an optimized key access to internal tables (i.e. to improve read performance), even for standard tables
  - To enable index access for hashed tables
  - Standard tables, whose primary table keys cannot be unique, can be provided with a means of ensuring that unique table entries are read. 
  - Typically used ... 
    - for large internal tables (that are populated once and infrequently changed) 
    - for smaller tables, especially standard tables, for ensuring uniqueness of entries (in standard tables, the primary key cannot be unique) 
    - if predominantly fast read accesses are required. Then non-unique sorted secondary table keys can be used, especially for existing internal tables because a later change of the table declaration does not affect exsisting statements.
    - if predominantly uniqueness is required. Then unique hash secondary table keys can be used. This is also true for smaller internal tables.
 - Note that defining secondary table keys involves additional administration costs such as additional memory consumption and regarding the key update
   - Unique secondary table keys are immediately updated, whereas non-unique secondary table keys are not (only when the table is accessed using the key).
   - The use of secondary table keys should be reserved for cases where the benefits outweigh the extra costs. So, it may not be advisable to use secondary table keys for very small tables or if you very often change the content of the table.
- For more details, see the programming guidelines for secondary keys: [Secondary
    Key (F1 docu for standard ABAP)](https://help.sap.com/doc/abapdocu_latest_index_htm/latest/en-US/abensecondary_key_guidl.htm "Guideline").

> [!NOTE]  
> - See examples of internal table declarations using the table keys mentioned above in the following section.
> - See more information and examples that focus on table access using keys and index below.
 
</details>

<p align="right"><a href="#top">⬆️ back to top</a></p>


## Creating Internal Tables and Types

You can declare internal tables and internal table types in [ABAP programs](https://help.sap.com/docs/abap-cloud/abap-keyword/abap-program) using the [`TYPES`](https://help.sap.com/docs/abap-cloud/abap-keyword/types) and [`DATA`](https://help.sap.com/docs/abap-cloud/abap-keyword/data) statements. The relevant syntax elements for internal tables are `TABLE OF` in combination 
with the additions [`TYPE`](https://help.sap.com/docs/abap-cloud/abap-keyword/data-type-abap-type)
or [`LIKE`](https://help.sap.com/docs/abap-cloud/abap-keyword/data-type-like).

``` abap
TYPES itab_type1 TYPE STANDARD TABLE OF data_type ...   "Standard table type
TYPES itab_type2 LIKE SORTED   TABLE OF data_object ... "Sorted table type

DATA  itab1      TYPE          TABLE OF data_type ...   "Standard table by default
DATA  itab2      TYPE HASHED   TABLE OF data_type ...   "Hashed table
DATA  itab3      TYPE                   itab_type1 ...  "Based on an existing internal table type 
DATA  itab4      LIKE                   itab1 ...       "Based on an existing internal table       
```

> [!NOTE]  
> - If the table category is not specified (`... TYPE TABLE OF ...`), it is automatically `... TYPE STANDARD TABLE OF ...`.
> - You can also create global table types in the ABAP Dictionary. This is not covered in the cheat sheet. 
> - Using [Runtime Type Creation (RTTC)](https://help.sap.com/docs/abap-cloud/abap-keyword/runtime-type-creation), you can define and  create new internal tables and table types as [type description objects](https://help.sap.com/docs/abap-cloud/abap-keyword/type-description-object) at runtime. For more information, see the [Dynamic Programming](06_Dynamic_Programming.md) ABAP cheat sheet. Also find a snippet on creating internal tables dynamically by specifying the type dynamically [below](#creating-internal-tables-dynamically).

The following code snippets contain various internal table declarations. It is intended to demonstrate a selection of the rich variety of possible internal tables mentioned in the previous sections, e.g. in *Table Keys in Internal Tables*.
In the examples, many of the internal tables are created using the structured type of a demo database table in the DDIC. The line type of the database table is automatically used when defining an internal table.

### Specifying Keys in Internal Table Declarations

<table>
<tr>
<td> Creating internal tables with ... </td> <td> Details/Code Snippet </td>
</tr>
<tr>
<td> Standard table keys </td>
<td>

``` abap
"Standard table without explicit primary table key specification.
"Note that STANDARD is not explicitly specified.
"Implicitly, the standard key is used; all non-numeric table fields
"make up the primary table key.
DATA it1 TYPE TABLE OF zdemo_abap_flsch.

"Explicitly specifying STANDARD for a standard table.
"Explicitly specifying the standard table key. The declaration
"corresponds to it1.
DATA it2 TYPE STANDARD TABLE OF zdemo_abap_flsch WITH DEFAULT KEY.

"Hashed table with unique standard table key
DATA it3 TYPE HASHED TABLE OF zdemo_abap_flsch WITH UNIQUE DEFAULT KEY.

"Sorted table with non-unique standard table key
DATA it4 TYPE SORTED TABLE OF zdemo_abap_flsch WITH NON-UNIQUE DEFAULT KEY.
``` 

</td>
</tr>
<tr>
<td> Primary table keys </td>
<td>


``` abap
"Specifying the primary table key
"In standard tables, only a non-unique key is possible.
"The following two examples are the same. NON-UNIQUE can be ommitted but
"is implicitly added.
DATA it5 TYPE TABLE OF zdemo_abap_flsch WITH NON-UNIQUE KEY carrid.
DATA it6 TYPE TABLE OF zdemo_abap_flsch WITH KEY carrid.

"Sorted tables: both UNIQUE and NON-UNIQUE possible
DATA it7 TYPE SORTED TABLE OF zdemo_abap_flsch WITH UNIQUE KEY carrid connid.
DATA it8 TYPE SORTED TABLE OF zdemo_abap_flsch WITH NON-UNIQUE KEY carrid connid cityfrom.

"Hashed tables: UNIQUE KEY must be specified
DATA it9 TYPE HASHED TABLE OF zdemo_abap_flsch WITH UNIQUE KEY carrid.

"Explicitly specifying the predefined name primary_key and listing the components.
"The example is the same as it5 and it6.
DATA it10 TYPE TABLE OF zdemo_abap_flsch WITH KEY primary_key COMPONENTS carrid.

"The following example is the same as it8.
DATA it11 TYPE SORTED TABLE OF zdemo_abap_flsch
  WITH NON-UNIQUE KEY primary_key COMPONENTS carrid connid cityfrom.

"Specifying an alias name for a primary table key.
"Only possible for sorted/hashed tables.
DATA it12 TYPE SORTED TABLE OF zdemo_abap_flsch
  WITH NON-UNIQUE KEY primary_key
  ALIAS p1 COMPONENTS carrid connid cityfrom.

"Specifying a key that is composed of the entire line using the
"predefined table_line.
"In the example, an alias name is defined for a primary table key.
DATA it13 TYPE HASHED TABLE OF zdemo_abap_flsch
  WITH UNIQUE KEY primary_key
  ALIAS p2 COMPONENTS table_line.
``` 

</td>
</tr>

<tr>
<td> Empty keys </td>
<td>


``` abap
"Empty keys are only possible for standard tables
DATA it14 TYPE TABLE OF zdemo_abap_flsch WITH EMPTY KEY.

"Empty primary table key, secondary table key specified
DATA it15 TYPE TABLE OF zdemo_abap_flsch WITH EMPTY KEY
  WITH UNIQUE SORTED KEY cities COMPONENTS cityfrom cityto.

"Excursion: The inline declaration in a SELECT statement
"produces a standard table with empty key.
SELECT * FROM zdemo_abap_flsch INTO TABLE @DATA(it16).
``` 

</td>
</tr>
<tr>
<td> Secondary table keys </td>
<td>


``` abap
"The following examples demonstrate secondary table keys that are
"possible for all table categories.
DATA it17 TYPE TABLE OF zdemo_abap_flsch                    "standard table
  WITH NON-UNIQUE KEY carrid connid                         "primary table key
  WITH UNIQUE SORTED KEY cities COMPONENTS cityfrom cityto. "secondary table key

DATA it18 TYPE HASHED TABLE OF zdemo_abap_flsch               "hashed table
  WITH UNIQUE KEY carrid connid
  WITH NON-UNIQUE SORTED KEY airports COMPONENTS airpfrom airpto.

DATA it19 TYPE SORTED TABLE OF zdemo_abap_flsch              "sorted table
  WITH UNIQUE KEY carrid connid
  WITH UNIQUE HASHED KEY countries COMPONENTS countryfr countryto.

"Multiple secondary keys are possible
DATA it20 TYPE TABLE OF zdemo_abap_flsch
  WITH NON-UNIQUE KEY primary_key COMPONENTS carrid connid
  WITH NON-UNIQUE SORTED KEY cities COMPONENTS cityfrom cityto
  WITH UNIQUE HASHED KEY airports COMPONENTS airpfrom airpto.

"Alias names for secondary table keys (and also for the primary
"table key in the example)
DATA it21 TYPE SORTED TABLE OF zdemo_abap_flsch
  WITH NON-UNIQUE KEY primary_key ALIAS k1 COMPONENTS carrid connid
  WITH NON-UNIQUE SORTED KEY cities ALIAS s1 COMPONENTS cityfrom cityto
  WITH UNIQUE HASHED KEY airports ALIAS s2 COMPONENTS airpfrom airpto.

"Excursion: Example of using table keys and alias names using a LOOP AT statement.
"All of the statements below are possible.
"Note that if the secondary table key is not specified (and if the USING KEY addition is not
"used in the example), the primary table key is respected by default. So, the first statement
"specifying the primary table key explicitly is the same as not specifying it.
"Further ABAP statements, such as READ or MODIFY, are available in which the key can be
"explicitly specified to process internal tables.
LOOP AT it21 INTO DATA(wa) USING KEY primary_key. 
  "LOOP AT it21 INTO DATA(wa) USING KEY k1.
  "LOOP AT it21 INTO DATA(wa) USING KEY cities.
  "LOOP AT it21 INTO DATA(wa) USING KEY s1.
  "LOOP AT it21 INTO DATA(wa) USING KEY airports.
  "LOOP AT it21 INTO DATA(wa) USING KEY s2.
  ...
ENDLOOP.
``` 

</td>
</tr>

</table>


<p align="right"><a href="#top">⬆️ back to top</a></p>

### Internal Tables Based on Locally Created Line/Table Types

The examples above demonstrate internal tables that are created using the structured type of a database table in the DDIC. 
The following example shows the pattern and various examples of declaring internal tables and types by including the local definition of structured data and internal table types for demonstration purposes.

Steps: 
1. Define a structured data type (locally or globally). 
   This is not necessary if you use, for example, the name of a database table or [CDS view](https://help.sap.com/docs/abap-cloud/abap-keyword/cds-view) in the internal table declaration. In these cases their line type is used automatically.
2. Define an internal table type.
3. Create the internal table, i.e. a data object that uses this type.

You can also create an internal table by ...
- combining the data object creation and table type definition in one step. 
- using an [inline declaration](https://help.sap.com/docs/abap-cloud/abap-keyword/inline-declaration). Such inline declarations are possible at suitable [declaration
positions](https://help.sap.com/docs/abap-cloud/abap-keyword/declaration-positions)
if the operand type can be fully determined, for example, using a
`DATA` statement (or [`FINAL`](https://help.sap.com/docs/abap-cloud/abap-keyword/final-inline-declaration-for-immutable-variables) for immutable variables).


``` abap
"Internal table creation steps based on a locally declared structure
"1. Defining line type locally
TYPES: BEGIN OF ls_loc,
          key_field TYPE i,
          char1     TYPE c LENGTH 10,
          char2     TYPE c LENGTH 10,
          num1      TYPE i,
          num2      TYPE i,
        END OF ls_loc.

"2. Defining internal table types
TYPES: tt_std    TYPE TABLE OF ls_loc WITH EMPTY KEY,
        tt_sorted TYPE SORTED TABLE OF ls_loc WITH NON-UNIQUE KEY key_field,
        tt_hashed TYPE HASHED TABLE OF ls_loc WITH UNIQUE KEY key_field.

"3. Creating internal tables from locally defined table types
DATA: it22 TYPE tt_std,
      it23 TYPE tt_sorted,
      it24 TYPE tt_hashed.

"Combining data object and table type definition
DATA it25 TYPE TABLE OF ls_loc WITH NON-UNIQUE KEY key_field.

"LIKE addition
"Internal table based on an already existing internal table using LIKE.
DATA it26 LIKE it25.
"In the following example, an internal table is created containing internal tables
"of the type of it25.
DATA it27 LIKE TABLE OF it25.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Overview of Line and Table Type Options with Internal Tables

This section explores various line and table type options when declaring internal tables. Examples have already been covered in the previous sections. Among the options are, for example: 
- Elementary line types based on elementary built-in ABAP types, locally declared elementary types, globally available elementary types such as DDIC data elements
- Line types based on both locally declared and globally available structured types
  - Among the globally available line types are, for example, DDIC structures, database tables and CDS objects such as CDS view entities
  - Note that internal tables can be created as [deep tables](https://help.sap.com/docs/abap-cloud/abap-keyword/deep-table). That is, internal tables can contain [deep](https://help.sap.com/docs/abap-cloud/abap-keyword/deep) components (references, internal tables or strings). Structures can also be components of internal tables. For more information, see the [Variants of Structures](02_Structures.md#variants-of-structures) in the *Structures* cheat sheet.
- Table types based on both locally declared and globally available table types
- References

> [!NOTE]  
> Types declared in the public visibility section of classes/interfaces are also globally visible and can be used for the creation.

<table>
<tr>
<td> Subject </td> <td> Details/Code Snippet </td>
</tr>

<tr>
<td> Elementary line types </td>
<td>


``` abap
*&---------------------------------------------------------------------*
*& Internal tables declared using elementary line types
*&---------------------------------------------------------------------*
"Note: In this case, the whole table line is the standard table key.

"Elementary built-in ABAP types
DATA it_elem_1 TYPE TABLE OF i.
DATA it_elem_2 TYPE TABLE OF string WITH EMPTY KEY.
DATA it_elem_3 TYPE TABLE OF xstring WITH EMPTY KEY.
DATA it_elem_4 TYPE TABLE OF utclong WITH EMPTY KEY.

"Note: As described above, the table key can consist of components of the
"line type or of the entire line using the pseudo component table_line. In
"case of elementary line types, table_line is the only option to refer to the
"component/entire line.
DATA it_elem_5 TYPE SORTED TABLE OF string WITH NON-UNIQUE KEY table_line.

"Locally declared elementary types
TYPES ty_c3 TYPE c LENGTH 3.
DATA it_elem_6 TYPE TABLE OF ty_c3 WITH EMPTY KEY.

"Apart from the globally available elementary built-in ABAP types, you can
"also use elementary types from the DDIC such as data elements that are
"visible anywhere. You can also refer to CDS simple types that
"constitute elementary data types.
DATA it_elem_7 TYPE TABLE OF timestamp WITH EMPTY KEY.
DATA it_elem_8 TYPE TABLE OF timestampl WITH EMPTY KEY.

"Globally available elementary types in the public visibility section of
"classes/interfaces
"Elementary type declared in an interface
DATA it_elem_9 TYPE TABLE OF zdemo_abap_get_data_itf=>occ_rate WITH EMPTY KEY.

"Note the syntax options when referring to components of local or global structures. 
"In the following example, a database table field is referred to using the database 
"table name, the component selector and the name of a field having an elementary data 
"type.
DATA it_elem_10 TYPE TABLE OF zdemo_abap_fli-carrid WITH EMPTY KEY.
"CDS view entity component
DATA it_elem_11 TYPE TABLE OF zdemo_abap_carr_ve-url WITH EMPTY KEY.
``` 

</td>
</tr>

<tr>
<td> Structured types </td>
<td>


``` abap
*&---------------------------------------------------------------------*
*& Internal tables declared using structured types
*&---------------------------------------------------------------------*

"Locally declared structured type
TYPES: BEGIN OF local_struct,
          comp1 TYPE i,
          comp2 TYPE string,
          comp3 TYPE c LENGTH 3,
        END OF local_struct.

DATA it_struc_1 TYPE SORTED TABLE OF local_struct WITH UNIQUE KEY comp1.

"Globally available structured types
"E.g. DDIC database tables
DATA it_struc_2 TYPE TABLE OF zdemo_abap_fli WITH EMPTY KEY.

"CDS objects such as ...
"CDS view entity
DATA it_struc_3 TYPE TABLE OF zdemo_abap_carr_ve WITH EMPTY KEY.
"CDS abstract entity
DATA it_struc_4 TYPE TABLE OF zdemo_abap_abstract_ent WITH EMPTY KEY.
"CDS table function
DATA it_struc_5 TYPE TABLE OF zdemo_abap_table_function WITH EMPTY KEY.

"Globally available structured types in the public visibility section of
"classes/interfaces
DATA it_struc_6 TYPE TABLE OF zcl_demo_abap_amdp=>fli_struc WITH EMPTY KEY.

"Many of the previous examples demonstrate flat line types.
"Deep line types are also possible, that is, the line type
"can include components such as strings, references, and internal
"tables.
TYPES: BEGIN OF loc_deep_struct,
          key_field TYPE i,
          char      TYPE c LENGTH 10,
          str       TYPE string,
          dref      TYPE REF TO i,
          struct    TYPE zdemo_abap_flsch,
          str_tab   TYPE string_table,
          tab       TYPE TABLE OF zdemo_abap_flsch WITH EMPTY KEY,
        END OF loc_deep_struct.

DATA it_struc_7 TYPE TABLE OF loc_deep_struct WITH EMPTY KEY.
``` 

</td>
</tr>
<tr>
<td> Table types </td>
<td>


``` abap
*&---------------------------------------------------------------------*
*& Internal tables declared using table types
*&---------------------------------------------------------------------*

"Locally declared table type (based on a locally declared structured type)
TYPES: BEGIN OF loc_struct,
          comp1 TYPE i,
          comp2 TYPE string,
          comp3 TYPE c LENGTH 3,
        END OF loc_struct,
        ty_tab_1 TYPE TABLE OF loc_struct WITH EMPTY KEY.

DATA it_tab_1 TYPE ty_tab_1.

"Locally declared table type (based on a globally available structured type)
TYPES ty_tab_2 TYPE TABLE OF zdemo_abap_fli WITH EMPTY KEY.
DATA it_tab_2 TYPE ty_tab_2.

"Globally available table types
"The following examples show released table types. They have an
"elementary line type.
DATA it_tab_3 TYPE string_table.
DATA it_tab_4 TYPE string_hashed_table.
DATA it_tab_5 TYPE xstring_table.

"Globally available table types in the public visibility section of
"classes/interfaces
DATA it_tab_6 TYPE zdemo_abap_get_data_itf=>carr_tab.
DATA it_tab_7 TYPE zcl_demo_abap_amdp=>flsch_tab.

"Creating an internal table based on the table type of an existing
"internal table
DATA it_tab_8 LIKE it_tab_7.
``` 

</td>
</tr>
<tr>
<td> References as line types </td>
<td>


``` abap
DATA it_ref_1 TYPE TABLE OF REF TO i.
DATA it_ref_2 TYPE TABLE OF REF TO string.
DATA it_ref_3 TYPE TABLE OF REF TO zdemo_abap_carr.

DATA it_ref_4 TYPE TABLE OF REF TO data.

"Such a table can hold a reference to any data type
it_ref_4 = VALUE #( ( NEW i( 3 ) ) "Elementary type
                    ( NEW string( `hello` ) ) "Elementary type
                    ( NEW zdemo_abap_flsch( carrid = 'XY' connid = '1234' ) ) "Structured type
                    ( NEW string_table( ( `a` ) ( `b` ) ( `c` ) ) ) "Table type
                  ).
``` 

</td>
</tr>


</table>


<p align="right"><a href="#top">⬆️ back to top</a></p>

### Creating Internal Tables By Inline Declaration 

```abap
"Table declared inline in the context of an assignment
"The examples show the copying of a table including the content
"on the fly and creating the table in one step. The data type of the
"declared variable is determined by the right side.
DATA string_tab TYPE string_table.

DATA(it_a) = string_tab.
DATA(it_b) = it_a.

"Using FINAL for creating immutable variables
FINAL(it_c) = it_a.
"For example, it is not possible to modify such a table in the following position.
"Find more information in the Data Types and Data Objects cheat sheet.
"APPEND INITIAL LINE TO it_c.

"As shown below and in other cheat sheets, constructor operators
"are handy when creating internal tables in place. The following
"examples uses the VALUE operator and an internal table type. You
"may also use the NEW operator to create anonymous data objects.
DATA(it_d) = VALUE string_table( ( `aaa` )
                                 ( `bbb` ) ).

TYPES it_type TYPE TABLE OF zdemo_abap_carr with empty key.
DATA(it_e) = VALUE it_type( ( carrid = 'XY' carrname = 'XY Airlines' )
                            ( carrid = 'YZ' carrname = 'Air YZ' ) ).

"Not providing any table lines means the table is initial
"and has the same effect as the declaration of it_g.
DATA(it_f) = VALUE string_table( ).
DATA it_g TYPE string_table.

DATA(it_h) = VALUE it_type( ).
DATA it_i TYPE it_type.

"Excursion
"Table declared inline in the context of a SELECT statement;
"a prior extra declaration of an internal table is not needed.
SELECT * FROM zdemo_abap_fli INTO TABLE @DATA(it_j).

"Instead of
DATA it_k TYPE TABLE OF zdemo_abap_fli WITH EMPTY KEY.
SELECT * FROM zdemo_abap_fli INTO TABLE @it_k.

"Using FINAL
SELECT * FROM zdemo_abap_fli INTO TABLE @FINAL(it_l).
```

<p align="right"><a href="#top">⬆️ back to top</a></p>




## Populating Internal Tables

> [!NOTE]  
> Various ABAP statements populate internal tables. The following sections cover a selection. ABAP SQL `SELECT`  statements are covered further down and in the [ABAP SQL](03_ABAP_SQL.md) cheat sheet.

### Copying Internal Tables

To copy internal table content from one table to another, you can use the assignment operator. Such an assignment (without a constructor expression) deletes the existing content in the target internal table. The example below assumes that the source and target table have compatible line types. Using inline declaration is helpful to avoid an additional internal table declaration with an appropriate type.

``` abap
itab = itab2.

DATA(itab3) = itab.
FINAL(itab4) = itab.
```

> [!NOTE]  
> - Internal tables can only be assigned to internal tables. 
> - Internal tables can be assigned to each other if their line types are [compatible](https://help.sap.com/docs/abap-cloud/abap-keyword/compatible) or [convertible](https://help.sap.com/docs/abap-cloud/abap-keyword/convertible).
> - An assignment can trigger an uncatchable exception if, for example, the target table is assigned a duplicate of a unique primary table key or secondary table key.
> - More information: [Conversion Rules for Internal Tables](https://help.sap.com/docs/abap-cloud/abap-keyword/conversion-rules-for-internal-tables)

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Using INSERT and APPEND Statements to Populate Internal Tables

You can use the ABAP keywords
[`INSERT`](https://help.sap.com/docs/abap-cloud/abap-keyword/insert-itab)
and [`APPEND`](https://help.sap.com/docs/abap-cloud/abap-keyword/append)
to add lines to internal tables.

<details>
  <summary>🟢 Click to expand for notes on using <code>APPEND</code> and <code>INSERT</code></summary>
  <!-- -->

-   `APPEND` ...
    -   always adds lines at the bottom of the internal table.
    -   is particularly suitable for standard tables where lines are managed
        by an index. When the statement is used, the system field
        `sy-tabix` is set to the index of the recently added
        line. `sy-tabix` is always set to the index with respect
        to the primary table index.
    -   cannot be used for hashed tables. For sorted tables,
        lines are appended only if they match the sort order, and no
        duplicate entries are created if the primary table key is unique.
        Therefore, `INSERT` should be used when adding lines to
        sorted tables.
-   `INSERT` ...
    -   can be used to add lines at a specific position in tables (by
        specifying the target index). In doing so, all the following
        lines are moved down one position.
    -   without specifying the position adds the lines at the bottom of
        the table in case of standard tables. However, when using
        `INSERT`, `sy-tabix` is not set unlike
        `APPEND`. In case of sorted tables, the line is
        automatically inserted at the correct position.
    - With `INSERT`, you can specify the position in the internal table at which lines are inserted after `INTO`. 
        - `... INTO TABLE itab ...`: Line is inserted in ...
          - standard tables as last line (i.e. appended) 
          - sorted tables in the sort order in accordance with primary key values
          - hashed table by the hash administration in accordance with primary key values
        - `... INTO itab INDEX n`: Possible for index tables. The line is inserted before the line with the line number `n` in the primary table index.
    -   Note: In the case of unique primary table keys, the table cannot have entries with duplicate
        keys. If a duplicate is inserted, the insertion fails and the
        system field `sy-subrc` is set to 4.
- What to use (for standard tables)? With the `INSERT` statement, you are prepared for a potential change of internal table definitions. It covers all table and key types. Consider potential issues when you change table/key types, and you use `APPEND` in your code. The ABAP cheat sheet examples often use `APPEND` statements, as standard tables are frequently used and those considerations are not relevant here. Additionally, explore constructor expressions for adding lines to internal tables.

</details>
<br>

<table>
<tr>
<td> Subject </td> <td> Details/Code Snippet </td>
</tr>
<tr>
<td> Adding a line to an internal table </td>
<td>

The example shows both a structure that is created using the `VALUE` operator as well as an existing structure that is added.

<br>

``` abap
APPEND VALUE #( comp1 = a comp2 = b ... ) TO itab.
APPEND struc TO itab.

INSERT VALUE #( comp1 = a comp2 = b ... ) INTO TABLE itab.
INSERT struc INTO TABLE itab.
```

</td>
</tr>

<tr>
<td> Adding an initial line </td>
<td>

... to an internal table without providing any field values.
<br>

``` abap
APPEND INITIAL LINE TO itab.

INSERT INITIAL LINE INTO TABLE itab.
```

</td>
</tr>
<tr>
<td> Adding a line and assigning the added line to a field symbol or data reference variable </td>
<td>

```abap
"When inserting single lines, you can specify the optional additions 
"ASSIGNING and REFERENCE INTO. If the insertion is successful, the 
"line is assigned to a field symbol or a data reference variable.
"The targets can also be created inline. 
APPEND VALUE #( comp1 = a comp2 = b ... ) TO itab ASSIGNING FIELD-SYMBOL(<fs>).
APPEND INITIAL LINE TO itab ASSIGNING <fs>.
INSERT INITIAL LINE INTO TABLE itab REFERENCE INTO DATA(dref).

"Note: Once assigned, you can then, for example, address individual components
"of the (initial) line and assign values, e.g. <fs>-comp = ... or dref->comp = ....
```

</td>
</tr>
<tr>
<td> Adding all lines from another internal table </td>
<td>

``` abap
APPEND LINES OF itab2 TO itab.

INSERT LINES OF itab2 INTO TABLE itab.
```

</td>
</tr>
<tr>
<td> Adding multiple lines from another internal table with a specified index range </td>
<td>

- Both `FROM` and `TO` are not mandatory in one statement. it is possible to use only one of them. 
- If you use only ...
  - `FROM`, all lines up to the last table entry are respected.
  - `TO`, all lines starting with the first table entry are respected. 

<br>

``` abap
APPEND LINES OF itab2 FROM 3 TO 5 TO itab.

APPEND LINES OF itab2 FROM 3 TO itab.

APPEND LINES OF itab2 TO 7 TO itab.

INSERT LINES OF itab2 FROM 5 TO 9 INTO TABLE itab.
```


</td>
</tr>

<tr>
<td> Inserting one line represented by a structure or multiple lines from another internal table at a specific position </td>
<td>

`FROM` and `TO` can be used here, too.

<br>

``` abap
INSERT struc INTO itab2 INDEX i.

INSERT LINES OF itab2 INTO itab INDEX i.
```

</td>
</tr>

</table>


<p align="right"><a href="#top">⬆️ back to top</a></p>

### Creating and Populating Internal Tables Using Constructor Expressions
The constructor expressions can be specified in/with various positions/statements in ABAP. In most of the following snippets, simple assignments are demonstrated.

> [!NOTE]  
> The following sections cover a selection. There are more constructor expressions used in the context of internal tables (e.g. for creating internal tables). Find more details in the [Constructor Expressions](05_Constructor_Expressions.md) cheat sheet.

#### VALUE Operator
As mentioned above, table lines that are constructed inline as
arguments to the `VALUE` operator, for example, can be added to
internal tables. In the following cases, internal tables are populated
using constructor expressions in the context of
[assignments](https://help.sap.com/docs/abap-cloud/abap-keyword/assignment).

<table>
<tr>
<td> Subject </td> <td> Details/Code Snippet </td>
</tr>
<tr>
<td> Populating an existing internal table by assigning an
internal table that is constructed inline </td>
<td>

In the example below, the internal table is populated by assigning an
internal table that is constructed inline with the `VALUE`
operator. The inline constructed table has two lines. `line`
represents an existing structure with a compatible line type. The
other line is constructed inline.

> [!NOTE]  
> - The extra pair of parentheses represents a table line. The `#` character indicates that the line type can be derived from the context. The assignment deletes the existing content of the internal table on the left side.
> - The existing content of the internal table is deleted, and the new content, which is created in place, is added.

<br>

``` abap
itab = VALUE #( ( line )
                ( comp1 = a comp2 = b ...  ) ).
```

</td>
</tr>

<tr>
<td> Creating an internal table by inline declaration and adding lines with a constructor expression </td>
<td>

``` abap
"Internal table type
TYPES it_type LIKE itab.

"Inline declaration
"The # character would not be possible here since the line type
"cannot be derived from the context.
DATA(it_in) = VALUE it_type( ( comp1 = a comp2 = b ... )
                             ( comp1 = c comp2 = d ...  ) ).

"Creating string tables
DATA(str_tab_a) = VALUE string_table( ( `Hallo` ) ( `World` ) ).                            
DATA(str_tab_b) = VALUE string_table( ).                            
"In the previous statement, the internal table is declared
"inline, however, no content, no table lines are provided. 
"This means that an initial string table was created. This 
"way, the statement has the same effect as the following 
"statement.
DATA str_tab_c TYPE string_table.
```

</td>
</tr>
<tr>
<td> <code>BASE</code> addition: Adding new lines without deleting existing content </td>
<td>

When you use the above assignments to an existing internal table (`itab = ...`), the internal table is initialized and the existing content is deleted. To add new lines without deleting existing content, use the  [`BASE`](https://help.sap.com/docs/abap-cloud/abap-keyword/value-internal-tables) addition.

<br>

``` abap
itab = VALUE #( BASE itab ( comp1 = a comp2 = b ... )
                          ( comp1 = c comp2 = d ... ) ).
```

</td>
</tr>
<tr>
<td> <code>LINES OF</code> addition: Adding lines of other tables </td>
<td>

... using the `LINES OF` addition to the `VALUE` operator.
Without the `BASE` addition, the existing content is deleted. It is assumed that the line type of the source table is compatible with that of the target table. You have multiple syntax options following the `LINES OF` addition, e.g. you can further determine and restrict the lines to be added using `FROM` and `TO`.
<br>

``` abap
itab = VALUE #( ( comp1 = a comp2 = b ...)
                ( comp1 = a comp2 = b ...)
                "All lines
                ( LINES OF itab2 )
                "More syntax options
                ( LINES OF itab3 FROM 2 TO 5 )
                ( LINES OF itab4 FROM 3 )
                ( LINES OF itab5 TO 7 )
                ( LINES OF itab6 STEP 2 )
                ( LINES OF itab7 USING KEY primary_key FROM 3 TO 6 )
                ... ).
```

</td>
</tr>

<tr>
<td> Iteration expressions with <code>FOR</code> </td>
<td>

Using the `VALUE` operator and iteration expressions with [`FOR`](https://help.sap.com/docs/abap-cloud/abap-keyword/for-iteration-expressions), you can create content of an internal table by evaluating one or more source tables. The expressions are covered in the [Constructor Expressions](05_Constructor_Expressions.md) cheat sheet.
<br>

```abap
TYPES ty_int_tab TYPE TABLE OF i WITH EMPTY KEY.
DATA(int_table_a) = VALUE ty_int_tab( ( 1 ) ( 2 ) ( 3 ) ( 4 ) ( 5 ) ).
DATA int_table_b TYPE ty_int_tab.
int_table_b = VALUE #( FOR wa_b IN int_table_a ( wa_b * 2 ) ).
"Table Content: 2 / 4 / 6 / 8 / 10
```


</td>
</tr>

</table>


<p align="right"><a href="#top">⬆️ back to top</a></p>

#### CORRESPONDING Operator and MOVE-CORRESPONDING Statements

<table>
<tr>
<td> Subject </td> <td> Details/Code Snippet </td>
</tr>
<tr>
<td> Copying the content of another (incompatible) internal table </td>
<td>

... using the
[`CORRESPONDING`](https://help.sap.com/docs/abap-cloud/abap-keyword/corresponding-component-operator) operator. 
- Note that the existing content is deleted.
- As an alternative to the `CORRESPONDING` operator, you can use [`MOVE-CORRESPONDING`](https://help.sap.com/docs/abap-cloud/abap-keyword/move-corresponding) statements. 
- The operator is particularly useful for incompatible source and target types. Value assignments are made based on identical components in the source and target. As shown further down, you can also specify mapping rules using the `MAPPING` addition.
- The example assumes that the line types of the source and target table are not compatible. However, if the line types are compatible, the syntax will also work.
- Several additions are possible. They can also be combined. Check the ABAP Keyword Documentation.

<br>

``` abap
itab = CORRESPONDING #( itab3 ).

MOVE-CORRESPONDING itab3 TO itab.
```

</td>
</tr>

<tr>
<td> <code>BASE</code>/<code>KEEPING TARGET LINES</code> additions: Copying content and retaining existing content </td>
<td>

... using the `CORRESPONDING` operator. 
The `KEEPING TARGET LINES` addition of the `MOVE-CORRESPONDING` statement preserves the table content.
<br>

``` abap
itab = CORRESPONDING #( BASE ( itab ) itab3 ).

MOVE-CORRESPONDING itab3 TO itab KEEPING TARGET LINES.
```

</td>
</tr>
<tr>
<td> <code>MAPPING</code> addition: Assigning components using mapping relationships </td>
<td>

- You can use the `MAPPING` addition of the `CORRESPONDING` operator to specify components of a source table that are assigned to the components of a target table in mapping relationships. 
- For elementary components, the assignment is made according to the associated assignment rules.

<br>

``` abap
itab = CORRESPONDING #( itab3 MAPPING a = c b = d ).
```

</td>
</tr>
<tr>
<td> <code>EXCEPT</code> addition: Excluding components from the assignment </td>
<td>

... using the `EXCEPT` addition to the `CORRESPONDING` operator.
- This is particularly useful if there are identically named components in the source and target tables that are not compatible or convertible. You can avoid syntax errors or runtime errors. 
- Instead of a component list, `EXCEPT` can also be followed by `*` to exclude all components that are not mentioned in a previous mapping of components. 
- If `EXCEPT *` is used without the `MAPPING` addition, all components remain initial.
<br>

``` abap
itab = CORRESPONDING #( itab3 EXCEPT e ).

itab = CORRESPONDING #( itab3 EXCEPT * ).
```

</td>
</tr>

<tr>
<td> <code>DISCARDING DUPLICATES</code> addition: Preventing runtime errors when duplicate lines are assigned </td>
<td>

... to the target table that is defined to accept only unique keys using the `DISCARDING DUPLICATES` addition of the `CORRESPONDING` operator. 
- In this case, the duplicate line is ignored in the source table. 
- The addition can also be specified with `MAPPING ...`.
<br>

``` abap
itab = CORRESPONDING #( itab2 DISCARDING DUPLICATES ).
```

</td>
</tr>

<tr>
<td> <code>DEEP</code>/<code>EXPANDING NESTED TABLES</code> additions: Copying data from deep internal tables </td>
<td>

- A deep internal table is a table with [deep](https://help.sap.com/docs/abap-cloud/abap-keyword/deep) line type, which means the table can itself contain internal tables as components, among others.
- The `BASE` addition does not delete the existing content. 
- See also the alternative `MOVE-CORRESPONDING` statements that use the `EXPANDING NESTED TABLES` addition.

<br>

``` abap
itab_nested2 = CORRESPONDING #( DEEP itab_nested1 ).

itab_nested2 = CORRESPONDING #( DEEP BASE ( itab_nested2 ) itab_nested1 ).

MOVE-CORRESPONDING itab_nested1 TO itab_nested2 EXPANDING NESTED TABLES.

MOVE-CORRESPONDING itab_nested1 TO itab_nested2 EXPANDING NESTED TABLES KEEPING TARGET LINES.
```

</td>
</tr>

<tr>
<td> <code>CORRESPONDING</code> with lookup table </td>
<td>

- You can construct an internal table by joining an internal table and a lookup table and comparing their components.
- Syntax pattern of the variant:  
    ```abap
    ... CORRESPONDING type|#( itab FROM lookup_tab 
                              USING [KEY key_name] a1 = b1 a2 = b2 ... 
                              [MAPPING ...] ) ...
    ```
- Find more information and code snippets in the [Constructor Expressions](05_Constructor_Expressions.md#corresponding-with-lookup-table) cheat sheet.

</td>
</tr>


</table>

> [!NOTE]  
> The `CL_ABAP_CORRESPONDING` class can be used for assignments. Find an example in the [Released ABAP Classes](22_Released_ABAP_Classes.md) cheat sheet.

<p align="right"><a href="#top">⬆️ back to top</a></p>

#### FILTER Operator

To create an internal table by copying data from another internal table and 
filtering out lines that do not meet the `WHERE` condition, you can use the [`FILTER`
operator](https://help.sap.com/docs/abap-cloud/abap-keyword/filter-filter-operator).

-   The
    `FILTER` operator constructs an internal table according to a specified type (which can be an explicitly specified, non-generic table type or the `#` character as a symbol for the [operand type](https://help.sap.com/docs/abap-cloud/abap-keyword/operand-type-abenoperand_type_glosry) before the first parenthesis).
- The lines for the new internal table are taken from an
    existing internal table based on conditions specified in a `WHERE` clause. Note that the table type of the existing internal table must be convertible into the specified target type.
-   The conditions can be based on either single values or a [filter
    table](https://help.sap.com/docs/abap-cloud/abap-keyword/filter-filter-table).
- Additions:

|Addition |Details |
|---|---|
|`USING KEY`  | Specifies the [table key](https://help.sap.com/docs/abap-cloud/abap-keyword/table-key) used to evaluate the `WHERE` condition: either a [sorted key](https://help.sap.com/docs/abap-cloud/abap-keyword/sorted-key) or a [hash key](https://help.sap.com/docs/abap-cloud/abap-keyword/hash-key). If the internal table does not have either of these, it must have a [secondary table key](https://help.sap.com/docs/abap-cloud/abap-keyword/secondary-table-key), which must be specified after `USING KEY`.  |
| `EXCEPT`   | Specifying `EXCEPT` means that those lines of the existing table are used that do not meet the condition specified in the `WHERE` clause. If `EXCEPT` is not specified, those lines of the existing table that meet the condition are used.  |

Examples:
```abap
"FILTER on conditions based on single values
"Assumption: The component num is of type i.
DATA itab1 TYPE SORTED TABLE OF struc WITH NON-UNIQUE KEY num.
DATA itab2 TYPE STANDARD TABLE OF struc WITH NON-UNIQUE SORTED KEY sec_key COMPONENTS num.
DATA itab3 TYPE HASHED TABLE OF struc WITH UNIQUE KEY num.

"The lines meeting the condition are respected.
"Note: The source table must have at least one sorted or hashed key.
"Here, the primary key is used
DATA(f1) = FILTER #( itab1 WHERE num >= 3 ).

"USING KEY primary_key explicitly specified; same as above
DATA(f2) = FILTER #( itab1 USING KEY primary_key WHERE num >= 3 ).

"EXCEPT addition
DATA(f3) = FILTER #( itab1 EXCEPT WHERE num >= 3 ).
DATA(f4) = FILTER #( itab1 EXCEPT USING KEY primary_key WHERE num >= 3 ).

"Secondary table key specified after USING KEY
DATA(f5) = FILTER #( itab2 USING KEY sec_key WHERE num >= 4 ).
DATA(f6) = FILTER #( itab2 EXCEPT USING KEY sec_key WHERE num >= 3 ).

"Note: In case of a hash key, exactly one comparison expression for each key component is allowed;
"only = as comparison operator possible.
DATA(f7) = FILTER #( itab3 WHERE num = 3 ).

"Using a filter table
"In the WHERE condition, the columns of source and filter table are compared. 
"Those lines in the source table are used for which at least one line in the filter 
"table meets the condition. EXCEPT and USING KEY are also possible.

DATA filter_tab1 TYPE SORTED TABLE OF i
  WITH NON-UNIQUE KEY table_line.

DATA filter_tab2 TYPE STANDARD TABLE OF i
  WITH EMPTY KEY
  WITH UNIQUE SORTED KEY line COMPONENTS table_line.

DATA(f8) = FILTER #( itab1 IN filter_tab1 WHERE num = table_line ).

"EXCEPT addition
DATA(f9) = FILTER #( itab1 EXCEPT IN filter_tab1 WHERE num = table_line ).

"USING KEY is specified for the filter table
DATA(f10) = FILTER #( itab2 IN filter_tab2 USING KEY line WHERE num = table_line ).

"USING KEY is specified for the source table, including EXCEPT
DATA(f11) = FILTER #( itab2 USING KEY sec_key EXCEPT IN filter_tab2 WHERE num = table_line ).
```

> [!NOTE]  
> More constructor expressions are available to deal with internal tables, for example the `REDUCE` operator. Find more information and examples in the [Constructor Expression cheat sheet](05_Constructor_Expressions.md).

<p align="right"><a href="#top">⬆️ back to top</a></p>

#### NEW Operator

Using the instance operator [`NEW`](https://help.sap.com/docs/abap-cloud/abap-keyword/new-instance-operator), you can create [anonymous data objects](https://help.sap.com/docs/abap-cloud/abap-keyword/anonymous-data-object), such as anonymous internal tables. You can access the lines, components or the entire data objects by [dereferencing](https://help.sap.com/docs/abap-cloud/abap-keyword/dereferencing-operator-abendereferencing_operat_glosry). For more information, refer to the  [Dynamic Programming](06_Dynamic_Programming.md) and [Constructor Expressions](05_Constructor_Expressions.md) cheat sheets.

```abap
TYPES: BEGIN OF s,
          a TYPE c LENGTH 3,
          b TYPE i,
        END OF s,
        tab_type TYPE TABLE OF s WITH EMPTY KEY.

"Creating and populating an anonymous data object
DATA(dref_tab) = NEW tab_type( ( a = 'aaa' b = 1 )
                               ( a = 'bbb' b = 2 ) ).

"Access by dereferencing
DATA(copy_deref_itab) = dref_tab->*.
DATA(read_line) = dref_tab->*[ 2 ].
DATA(read_comp) = dref_tab->*[ 1 ]-a.
dref_tab->*[ 1 ]-a = 'zzz'.
ASSERT dref_tab->*[ 1 ]-a = 'zzz'.
INSERT VALUE s( a = 'yyy' b = 3 ) INTO TABLE dref_tab->*.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Example: Exploring Populating Internal Tables

Expand the following collapsible section for example code. To try it out, create a demo class named `zcl_demo_abap`. If it already exists, reuse it. Otherwise, create a new class with a different name. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. 
The example is set up to display output in the console, but only for few data objects. You may want to set a break point at the earliest possible position and walk through the example in the debugger. This will allow you to double-click on data objects and observe how the different statements affect their contents.

<details>
  <summary>🟢 Click to expand for a code example</summary>
  <!-- -->

```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.

ENDCLASS.



CLASS zcl_demo_abap IMPLEMENTATION.

  METHOD if_oo_adt_classrun~main.

    "Populating internal tables by adding a line (structure) using
    "APPEND ... TO/INSERT ... INTO

    TYPES: BEGIN OF st_a,
             num  TYPE i,
             str  TYPE string,
             char TYPE c LENGTH 2,
           END OF st_a,
           ty_tab_a TYPE TABLE OF st_a WITH EMPTY KEY.
    DATA it_a TYPE ty_tab_a.

    "Adding a line created inline
    APPEND VALUE #( num = 1 str = `A` char = 'bb' ) TO it_a.
    INSERT VALUE #( num = 2 str = `C` char = 'dd' ) INTO TABLE it_a.

    "Adding an existing line
    DATA(struc_a) = VALUE st_a( num = 3 str =  `E` char = 'ff' ).
    "Structure whose components are assigned individually using the
    "structure component selector
    DATA struc_b TYPE st_a.
    struc_b-num = 4.
    struc_b-str =  `G`.
    struc_b-char = 'hh'.

    APPEND struc_a TO it_a.
    INSERT struc_b INTO TABLE it_a.

**********************************************************************
    "INITIAL LINE addition
    "Adding an initial line

    APPEND INITIAL LINE TO it_a.
    INSERT INITIAL LINE INTO TABLE it_a.

**********************************************************************
    "ASSIGNING/REFERENCE INTO additions

    "Adding a line and assigning the added line to a field symbol or
    "data reference variable

    "Creating field symbol inline
    APPEND VALUE st_a( num = 5 str =  `I` char = 'jj' ) TO it_a ASSIGNING FIELD-SYMBOL(<fs_a>).
    "Addressing individual components
    ASSERT <fs_a>-num = 5.
    <fs_a>-num = 123.

    FIELD-SYMBOLS <fs_b> TYPE st_a.
    DATA(struc_c) = VALUE st_a( num = 6 ).
    INSERT struc_c INTO TABLE it_a ASSIGNING <fs_b>.
    <fs_b>-str =  `K`.

    "Adding an initial line
    "The examples use data reference variables.
    "Using inline declaration
    APPEND INITIAL LINE TO it_a REFERENCE INTO DATA(dref_a).
    dref_a->num = 7.
    DATA dref_b TYPE REF TO st_a.
    INSERT INITIAL LINE INTO TABLE it_a REFERENCE INTO dref_b.
    dref_b->num = 8.

    DO 3 TIMES.
      APPEND INITIAL LINE TO it_a REFERENCE INTO dref_b.
      dref_b->* = VALUE #( num = sy-index str = sy-index char = sy-index ).
    ENDDO.

**********************************************************************
    "LINES OF addition
    "Adding all lines from another internal table

    "Adding lines to one internal table that are all added to
    "another one
    DATA it_b TYPE ty_tab_a.
    INSERT VALUE #( num = 99 str =  `L` char = 'mm' ) INTO TABLE it_b.
    INSERT VALUE #( num = 100 str =  `N` char = 'oo' ) INTO TABLE it_b.

    APPEND LINES OF it_b TO it_a.
    INSERT LINES OF it_b INTO TABLE it_a.

**********************************************************************
    "Adding multiple lines from another internal table with
    "a specified index range

    APPEND LINES OF it_a FROM 5 TO 7 TO it_b.
    APPEND LINES OF it_a FROM 12 TO it_b. "further lines up to the last line
    APPEND LINES OF it_a TO 3 TO it_b.  "all lines from the start up to the specified index
    INSERT LINES OF it_a FROM 8 TO 10 INTO TABLE it_b.

**********************************************************************
    "INDEX addition
    "Inserting one line or multiple lines from another internal table at
    "a specific position. To be used for index tables.

    INSERT VALUE #( num = 9 str =  `P` char = 'qq' ) INTO it_b INDEX 2.
    INSERT LINES OF VALUE ty_tab_a( ( num = 10 str =  `R` ) ( num = 11 str =  `S` ) ) INTO it_b INDEX 5.
    "FROM and TO can also be used
    INSERT LINES OF it_a FROM 1 TO 3 INTO it_b INDEX 1.

**********************************************************************
    "Using the VALUE operator

    DATA(struc_d) = VALUE st_a( num = 11 str =  `T` char = 'uu' ).
    DATA it_c TYPE ty_tab_a.

    "Adding an existing line and a line created inline
    it_c = VALUE #( ( struc_d )
                    ( num = 11 str =  `V` char = 'ww' ) ).

    "Creating an internal table by inline declaration and adding lines with VALUE
    DATA(it_d) = VALUE ty_tab_a( ( num = 12 str =  `X` char = 'yy' )
                                 ( num = 13 str =  `Z` char = 'aa' )
                                 ( struc_d ) ).

    "******* BASE addition *******
    "Adding new lines without deleting existing content
    it_d =  VALUE #( BASE it_d ( num = 14 str =  `B` char = 'cc' )
                               ( num = 15 str =  `D` char = 'ee' ) ).

    "******* LINES OF addition *******
    "Adding lines of other tables
    it_d = VALUE #( ( LINES OF it_c ) ). "No BASE addition, existing content is deleted

    it_c = VALUE #( BASE it_c ( num = 16 str =  `F` char = 'gg' )
                              ( LINES OF it_d ) ).

**********************************************************************
    "CORRESPONDING operator / MOVE-CORRESPONDING statements

    "Creating and populating demo internal tables
    TYPES: BEGIN OF st_b,
             num    TYPE i,
             char   TYPE c LENGTH 2,
             comp_a TYPE string,
           END OF st_b,
           ty_tab_b TYPE TABLE OF st_b WITH EMPTY KEY,
           BEGIN OF st_c,
             num    TYPE i,
             char   TYPE c LENGTH 2,
             comp_b TYPE string,
           END OF st_c,
           ty_tab_c TYPE TABLE OF st_c WITH EMPTY KEY.

    DATA(it_e_original) = VALUE ty_tab_b( ( num = 1 char = 'aa' comp_a = `B` )
                                          ( num = 2 char = 'cc' comp_a = `D` ) ).
    DATA(it_f_original) = VALUE ty_tab_c( ( num = 3 char = 'ee' comp_b = `F` )
                                          ( num = 4 char = 'gg' comp_b = `H` ) ).

    DATA(it_e) = it_e_original.
    DATA(it_f) = it_f_original.

    "Copying the content of another internal table respecting identically
    "named components
    "it_f -> it_e
    it_e = CORRESPONDING #( it_f ).

    "it_e -> it_f
    it_e = it_e_original.
    MOVE-CORRESPONDING it_e TO it_f.

    "******* BASE addition / /KEEPING TARGET LINES addition *******
    "Copying content and retaining existing content
    it_e = it_e_original.
    it_f = it_f_original.

    it_e = CORRESPONDING #( BASE ( it_e ) it_f ).

    it_e = it_e_original.
    it_f = it_f_original.
    MOVE-CORRESPONDING it_e TO it_f KEEPING TARGET LINES.

    "******* MAPPING addition *******
    "Assigning components using mapping relationships
    it_e = it_e_original.
    it_f = it_f_original.

    it_e = CORRESPONDING #( it_f MAPPING comp_a = comp_b ).
    it_e = it_e_original.
    it_f = CORRESPONDING #( BASE ( it_f ) it_e MAPPING comp_b = comp_a ). "Retaining content with BASE

    "******* EXCEPT addition *******
    "Excluding components from the assignment
    it_e = it_e_original.
    it_f = it_f_original.

    it_e = CORRESPONDING #( it_f EXCEPT char ).

    it_e = it_e_original.
    it_f = CORRESPONDING #( it_e MAPPING comp_b = comp_a EXCEPT * ). "Mapping components

    "******* DISCARDING DUPLICATES addition *******
    "Preventing runtime errors when duplicate lines are assigned
    it_e = VALUE #( ( num = 1 char = 'aa' comp_a = `B` )
                    ( num = 1 char = 'cc' comp_a = `D` ) ).

    DATA it_g TYPE SORTED TABLE OF st_b WITH UNIQUE KEY num.

    "The statement commented out raises the runtime error ITAB_DUPLICATE_KEY.
    "it_g = CORRESPONDING #( it_e ).
    it_g = CORRESPONDING #( it_e DISCARDING DUPLICATES ).

    "******* DEEP addition / EXPANDING NESTED TABLES addition *******
    "Handling deep components such as nested internal tables

    "Creating and populating demo internal tables
    TYPES: BEGIN OF st_d,
             char_a TYPE c LENGTH 2,
             char_b TYPE c LENGTH 2,
           END OF st_d,
           BEGIN OF st_e,
             char_b TYPE c LENGTH 2,
             char_c TYPE c LENGTH 2,
           END OF st_e,
           BEGIN OF st_f,
             comp1 TYPE c LENGTH 2,
             comp2 TYPE c LENGTH 2,
             comp3 TYPE TABLE OF st_d WITH EMPTY KEY,
           END OF st_f,
           BEGIN OF st_g,
             comp2 TYPE c LENGTH 2,
             comp3 TYPE TABLE OF st_e WITH EMPTY KEY,
             comp4 TYPE c LENGTH 2,
           END OF st_g,
           ty_tab_d TYPE TABLE OF st_f WITH EMPTY KEY,
           ty_tab_e TYPE TABLE OF st_g WITH EMPTY KEY.

    DATA(it_h_original) = VALUE ty_tab_d(
      ( comp1 = 'a1' comp2 = 'a2' comp3 = VALUE #( ( char_a = 'a3' char_b = 'a4' ) ( char_a = 'a5' char_b = 'a6' ) ) )
      ( comp1 = 'b1' comp2 = 'b2' comp3 = VALUE #( ( char_a = 'b3' char_b = 'b4' ) ( char_a = 'b5' char_b = 'b6' ) ) ) ).

    DATA(it_i_original) = VALUE ty_tab_e(
      ( comp2 = 'c1' comp3 = VALUE #( ( char_b = 'c2' char_c = 'c3' ) ( char_b = 'c4' char_c = 'c5' ) ) comp4 = 'c6' )
      ( comp2 = 'd1' comp3 = VALUE #( ( char_b = 'd2' char_c = 'd3' ) ( char_b = 'd4' char_c = 'd5' ) ) comp4 = 'd6' ) ).

    DATA(it_h) = it_h_original.
    DATA(it_i) = it_i_original.

    "Compare the output of the examples
    out->write( `******* CORRESPONDING *******` ).
    "Note: The following example uses just CORRESPONDING. The outcome of the assignment
    "is a different one compared to using DEEP. Refer to the ABAP Keyword Documentation
    "for more details.
    it_h = CORRESPONDING #( it_i ).
    out->write( it_h ).

    out->write( `******* CORRESPONDING ... DEEP *******` ).
    it_h = CORRESPONDING #( DEEP it_i ).
    out->write( it_h ).

    out->write( `******* CORRESPONDING ... DEEP BASE *******` ).
    it_h = it_h_original.
    it_h = CORRESPONDING #( DEEP BASE ( it_h ) it_i ).
    out->write( it_h ).

    out->write( `******* MOVE-CORRESPONDING ... EXPANDING NESTED TABLES *******` ).
    it_h = it_h_original.
    MOVE-CORRESPONDING it_i TO it_h EXPANDING NESTED TABLES.
    out->write( it_h ).

    out->write( `******* MOVE-CORRESPONDING ... EXPANDING NESTED TABLES KEEPING TARGET LINES *******` ).
    it_h = it_h_original.
    MOVE-CORRESPONDING it_i TO it_h EXPANDING NESTED TABLES KEEPING TARGET LINES.
    out->write( it_h ).
  ENDMETHOD.
ENDCLASS.
```
</details>  

<p align="right"><a href="#top">⬆️ back to top</a></p>


## Reading Single Lines from Internal Tables

There are three different ways to specify the line to read:

- by index (only index tables)
- by table keys (only tables for which a key is defined)
- by free key

The following code snippets include [`READ TABLE`](https://help.sap.com/docs/abap-cloud/abap-keyword/read-table-itab) statements and [table expressions](https://help.sap.com/docs/abap-cloud/abap-keyword/itab-table-expressions-table-exp) to read from internal tables.
Note that you can also use ABAP SQL `SELECT` statements to read from internal tables. This is covered further down.

### Determining the Target Area when Reading Single Lines in READ TABLE Statements

<table>

<tr>
<td> Target Area </td> <td> Notes </td>
</tr>

<tr>
<td> 

Data object

 </td>

 <td> 

- Used to copy a line to a data object using the addition `INTO`.
- After the copying, the line found exists separately in the internal table and in the data object. 
- If you change the data object or the table line, the change does not affect the other. 
- However, you can modify the copied table line and use a `MODIFY` statement to modify the table based on the modified table line (see below). 
- The `TRANSPORTING` addition specifies which components to copy. If it is not specified, all components are respected.
    
<br>

``` abap
"dobj must have the table's line type
READ TABLE itab INTO dobj ...   

READ TABLE itab INTO DATA(dobj_inl) ...

READ TABLE itab INTO ... TRANSPORTING comp1 [comp2 ... ].
```

 </td>
</tr>

<tr>
<td> 

Field symbol

 </td>

 <td> 

- Assigning a line to a [field symbol](https://help.sap.com/docs/abap-cloud/abap-keyword/field-symbol),
  for example, using an inline declaration (`... ASSIGNING FIELD-SYMBOL(<fs>) ...`). 
- When you then access the field symbol, it means that you access the found table line. There is no actual copying of content. Therefore, modifying the field symbol means
    modifying the table line directly. 
- Note that you cannot use the `TRANSPORTING` addition since the entire table is assigned to the field symbol.

<br>

``` abap
"The field symbol must have an appropriate type.
READ TABLE itab ASSIGNING <fs1> ...                 

"Inline declaration
READ TABLE itab ASSIGNING FIELD-SYMBOL(<fs2>) ...   
```

 </td>
</tr>

<tr>
<td> 

Data reference variable

 </td>

 <td> 

- Reading a line into a [data reference variable](https://help.sap.com/docs/abap-cloud/abap-keyword/data-reference-variable) using `REFERENCE INTO`. 
- In this case, no copying takes place. 
- If you want to address the line, you must first [dereference](https://help.sap.com/docs/abap-cloud/abap-keyword/dereferencing-operator-abendereferencing_operat_glosry) the data reference. 
- You cannot use the addition `TRANSPORTING`.

<br>

``` abap
"The data reference variable must have an appropriate type.
READ TABLE itab REFERENCE INTO dref ...

"Inline declaration
READ TABLE itab REFERENCE INTO DATA(dref_inl) ...
```

 </td>
</tr>

</table>

> [!TIP]
> Which to use then? Since all syntax options basically provide similar
functionality, your use case, the
performance or readability of the code may play a role. For more information, see 
the programming guidelines for the [target
area (F1 docu for standard ABAP)](https://help.sap.com/doc/abapdocu_latest_index_htm/latest/en-US/abentable_output_guidl.htm "Guideline").
A use case for `INTO dobj` is when the table should
not be changed using the copied table line. However, copying comes
at a performance cost. Imagine that your table contains many columns or
nested components. In this case, it is advisable not to copy at all (although you can use 
the `TRANSPORTING` addition to restrict the fields to be copied).

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Reading Single Lines by Index

<table>
<tr>
<td> Statement </td> <td> Details/Code Snippet </td>
</tr>
<tr>
<td> <code>READ TABLE</code> </td>
<td>

The following example shows `READ TABLE` statements to read a single line from an internal table by specifying the index. You can use the addition `USING KEY` to specify a table key and thus explicitly determine the table index to use. If the table has a sorted secondary
key, the addition can be specified and the line to be read is then determined from its secondary table index. If the primary table key is
specified by its name `primary_key`, the table must be an index table, and the behavior is the same as if `USING KEY` was
not specified.
Note that the examples only show reading into a work area. Other targets are possible as shown above. 

<br>

``` abap
"Primary table index is used by default
READ TABLE itab INTO wa INDEX i.

"Primary table index is used, primary key's default name specified explicitly 
READ TABLE itab INTO wa INDEX i USING KEY primary_key.

"Secondary table index is used (assuming a secondary table key sec_key exists) 
READ TABLE itab INTO wa INDEX i USING KEY sec_key.

"Note: You can also use alias names for the keys if specified.
```

</td>
</tr>

<tr>
<td> Table expressions </td>
<td>

Using [table
expressions](https://help.sap.com/docs/abap-cloud/abap-keyword/itab-table-expressions-table-exp),
the read result is stored in a variable that can be declared inline.
The number in the square brackets represents the index. A line that is
not found results in an runtime error. To avoid an error, you can
use a [`TRY ... CATCH ... ENDTRY.`](https://help.sap.com/docs/abap-cloud/abap-keyword/try) block.

Find more information about syntax related to table expressions [further down](#table-expressions).
<br>

``` abap
"In the examples, integer values are specified for the index.
DATA(lv1) = itab[ 1 ].

TRY.
  DATA(lv2) = itab[ 2 ].
  CATCH cx_sy_itab_line_not_found.
  ...
ENDTRY.

DATA(lv3) = itab[ KEY primary_key INDEX 3 ].

"Copying a table line via table expression and embedding in constructor expression
DATA(lv4) = VALUE #( itab[ 4 ] ).

"Reading into data reference variable using the REF operator
DATA(lv5_ref) = REF #( itab[ 5 ] ).
```

</td>
</tr>
<tr>
<td> Avoiding an exception when using table expressions </td>
<td>

When you read a non-existent line using a table expression, you may not want to throw an exception. You can also embed the table expression
in a constructor expression using the `OPTIONAL` addition. This way, an unsuccessful read will not trigger the 
exception. The result returned is a line with initial values.
Alternatively, you can use the `DEFAULT` addition to return a
default line in case of an unsuccessful read operation, which can also be another table expression or constructor expression.

<br>

``` abap
DATA(line1) = VALUE #( itab[ 6 ] OPTIONAL ).

DATA(line2) = VALUE #( itab[ 7 ] DEFAULT itab[ 1 ]  ).
DATA(line3) = VALUE #( itab[ 8 ] DEFAULT VALUE #( ) ).
```


</td>
</tr>


</table>


<p align="right"><a href="#top">⬆️ back to top</a></p>

### Reading Single Lines Using Table Keys

Lines can be read by explicitly specifying the table keys or the alias names, if any.


<table>
<tr>
<td> Statement </td> <td> Details/Code Snippet </td>
</tr>
<tr>
<td> <code>READ TABLE</code> </td>
<td>

``` abap
"Example internal table with primary and secondary table key and alias names
"Assumption: All components are of type i

DATA it TYPE SORTED TABLE OF struc
  WITH NON-UNIQUE KEY primary_key ALIAS pk COMPONENTS a b
  WITH NON-UNIQUE SORTED KEY sec_key ALIAS sk COMPONENTS c d.

"Primary table key
READ TABLE it INTO wa WITH TABLE KEY primary_key COMPONENTS a = 1 b = 2.

"Alias
READ TABLE it INTO wa WITH TABLE KEY pk COMPONENTS a = 1 b = 2.

"Secondary table key
READ TABLE it INTO wa WITH TABLE KEY sec_key COMPONENTS c = 3 d = 4.

"Alias
READ TABLE it INTO wa WITH TABLE KEY sk COMPONENTS c = 3 d = 4.

"Reading a line based on keys specified in a work area
"Work area containing primary and secondary table key values; the line type
"must be compatible to the internal table
DATA(pr_keys) = VALUE struc( a = 1 b = 2 ).

DATA(sec_keys) = VALUE struc( c = 3 d = 4 ).

READ TABLE it FROM pr_keys INTO wa.

"If USING KEY is not specified, the primary table key is used.
"If it is used, the specified table key is used.
READ TABLE it FROM pr_keys USING KEY primary_key INTO wa.

READ TABLE it FROM sec_keys USING KEY sec_key INTO wa.

"Alias
READ TABLE it FROM sec_keys USING KEY sk INTO wa.
```

</td>
</tr>

<tr>
<td> Table expressions </td>
<td>

Find more information about syntax related to table expressions [further down](#table-expressions).


``` abap
line = it[ TABLE KEY primary_key COMPONENTS a = 1 b = 2 ].

"The addition COMPONENTS is optional; same as above
line = it[ TABLE KEY primary_key a = 1 b = 2 ].

"Primary key alias
line = it[ TABLE KEY pk a = 1 b = 2 ].

"Secondary table key
line = it[ TABLE KEY sec_key c = 3 d = 4 ].

"Secondary table key alias
line = it[ TABLE KEY sk c = 3 d = 4 ].

"Note the section further down about just using KEY (instead of TABLE KEY).
```

</td>
</tr>

</table>



<p align="right"><a href="#top">⬆️ back to top</a></p>

### Reading Single Lines Using a Free Key

The specified components used as keys need not be part of a table key.

<table>
<tr>
<td> Statement </td> <td> Details/Code Snippet </td>
</tr>
<tr>
<td> <code>READ TABLE</code> </td>
<td>

``` abap
"Note: Table keys are specified with the ... WITH TABLE KEY ... addition, 
"free keys with ... WITH KEY ....
READ TABLE it INTO wa WITH KEY b = 2.
```

</td>
</tr>

<tr>
<td> Table expressions </td>
<td>


``` abap
line = it[ b = 2 ].
```

</td>
</tr>

</table>



<p align="right"><a href="#top">⬆️ back to top</a></p>

### Examples of Addressing Individual Components of Read Lines

When reading single lines in general, you can also address individual
components of the line using the [component
selector](https://help.sap.com/docs/abap-cloud/abap-keyword/component-selector)
`-` (or the [object component selector](https://help.sap.com/docs/abap-cloud/abap-keyword/object-component-selector-abenobject_component_select_glosry) `->` or the [dereferencing
operator](https://help.sap.com/docs/abap-cloud/abap-keyword/dereferencing-operator-abendereferencing_operat_glosry)
`->*` in the case of data reference variables).

You can also use [`ASSIGN`](https://help.sap.com/docs/abap-cloud/abap-keyword/assign) statements to assign components (and more) to [field symbols](https://help.sap.com/docs/abap-cloud/abap-keyword/field-symbol). See the [Example: Exploring READ TABLE Statements and Table Expressions](#example-exploring-read-table-statements-and-table-expressions) below.

``` abap
DATA(comp1) = it[ b = 2 ]-c.

READ TABLE it INTO DATA(wa) WITH KEY b = 2.
DATA(comp2) = wa-c.

READ TABLE it ASSIGNING FIELD-SYMBOL(<fs>) WITH KEY b = 2.
DATA(comp3) = <fs>-c.

READ TABLE it REFERENCE INTO DATA(dref) WITH KEY b = 2.
DATA(comp4) = dref->c.

"It is also possible to specify the dereferencing operator
"with the component selector.
DATA(comp5) = dref->*-c.

"Note: When using field symbols and data reference variables as target areas, 
"and you modify their content (the examples above only show reads), you can directly 
"edit the line in the internal table (because the field symbols/data reference 
"variable points to the line). This does not apply to work areas that creates 
"local copies. However, you can modify the content of the work area and then, 
"for example, use a MODIFY statement to edit the line in the internal table as 
"shown further down. 
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Excursions with READ TABLE Statements

#### System Field Setting in READ TABLE Statements

- For example, for checking if a line is found (`sy-subrc`) and stored in the target area, and what the index of the line is (`sy-tabix`). 
- Find more information [here](https://help.sap.com/docs/abap-cloud/abap-keyword/read-table-itab)

```abap
TYPES: BEGIN OF s_demo,
         comp1 TYPE i,
         comp2 TYPE i,
       END OF s_demo,
       tab_type_sorted             TYPE SORTED TABLE OF s_demo WITH UNIQUE KEY comp1,
       tab_type_std                TYPE STANDARD TABLE OF s_demo WITH NON-UNIQUE KEY comp1,
       tab_type_hashed             TYPE HASHED TABLE OF s_demo WITH UNIQUE KEY comp1,
       tab_type_std_sorted_sec_key TYPE STANDARD TABLE OF s_demo WITH EMPTY KEY
                                                       WITH NON-UNIQUE SORTED KEY sec_so COMPONENTS comp1,
       tab_type_std_hash_sec_key   TYPE STANDARD TABLE OF s_demo WITH EMPTY KEY
                                                       WITH UNIQUE HASHED KEY sec_ha COMPONENTS comp1.                                                                 .

DATA(itab_sorted) = VALUE tab_type_sorted( ( comp1 = 1 comp2 = 11 )
                                           ( comp1 = 2 comp2 = 22 )
                                           ( comp1 = 3 comp2 = 33 ) ).

DATA itab_std TYPE tab_type_std.
itab_std = itab_sorted.
DATA itab_hashed TYPE tab_type_hashed.
itab_hashed = itab_sorted.
DATA itab_std_so_sec TYPE tab_type_std_sorted_sec_key.
itab_std_so_sec = itab_sorted.
DATA itab_std_ha_sec TYPE tab_type_std_hash_sec_key.
itab_std_ha_sec = itab_sorted.

"--------------- Line found ---------------

"Standard table
READ TABLE itab_std ASSIGNING FIELD-SYMBOL(<fs1>) WITH TABLE KEY primary_key COMPONENTS comp1 = 1.
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 1.
ASSERT <fs1> IS ASSIGNED.

"Sorted table
READ TABLE itab_sorted ASSIGNING FIELD-SYMBOL(<fs2>) WITH TABLE KEY primary_key COMPONENTS comp1 = 1.
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 1.
ASSERT <fs2> IS ASSIGNED.

"Note: sy-tabix is not set here as a hash key is used.
READ TABLE itab_hashed ASSIGNING FIELD-SYMBOL(<fs3>) WITH TABLE KEY primary_key COMPONENTS comp1 = 1.
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 0.
ASSERT <fs3> IS ASSIGNED.

"Standard table, sorted secondary table key
READ TABLE itab_std_so_sec ASSIGNING FIELD-SYMBOL(<fs4>) WITH TABLE KEY sec_so COMPONENTS comp1 = 1.
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 1.
ASSERT <fs4> IS ASSIGNED.

"Standard table, hashed secondary table key
READ TABLE itab_std_ha_sec ASSIGNING FIELD-SYMBOL(<fs5>) WITH TABLE KEY sec_ha COMPONENTS comp1 = 1.
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 0.
ASSERT <fs5> IS ASSIGNED.

"--------------- Line not found ---------------

"Standard table, primary table key
READ TABLE itab_std ASSIGNING FIELD-SYMBOL(<fs6>) WITH TABLE KEY primary_key COMPONENTS comp1 = 10.
ASSERT sy-subrc = 4.
ASSERT sy-tabix = 0.
ASSERT <fs6> IS NOT ASSIGNED.

"Sorted table, primary table key
"Note: A binary search is performed in this case and a line was not found (sy-subrc = 8).
"      The sy-tabix value is set to the number of table lines plus 1. The value 8 for sy-subrc
"      also means not found, but indicates that sy-tabix is set in a different way.
READ TABLE itab_sorted ASSIGNING FIELD-SYMBOL(<fs7>) WITH TABLE KEY primary_key COMPONENTS comp1 = 10.
ASSERT sy-subrc = 8.
ASSERT sy-tabix = 4.
ASSERT <fs7> IS NOT ASSIGNED.

"Hashed table, primary table key
READ TABLE itab_hashed ASSIGNING FIELD-SYMBOL(<fs8>) WITH TABLE KEY primary_key COMPONENTS comp1 = 10.
ASSERT sy-subrc = 4.
ASSERT sy-tabix = 0.
ASSERT <fs8> IS NOT ASSIGNED.

"Standard table, sorted secondary table key
READ TABLE itab_std_so_sec ASSIGNING FIELD-SYMBOL(<fs9>) WITH TABLE KEY sec_so COMPONENTS comp1 = 10.
ASSERT sy-subrc = 8.
ASSERT sy-tabix = 4.
ASSERT <fs9> IS NOT ASSIGNED.

"Standard table, hashed secondary table key
READ TABLE itab_std_ha_sec ASSIGNING FIELD-SYMBOL(<fs10>) WITH TABLE KEY sec_ha COMPONENTS comp1 = 10.
ASSERT sy-subrc = 4.
ASSERT sy-tabix = 0.
ASSERT <fs10> IS NOT ASSIGNED.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

#### Specifying a WHERE Condition in READ TABLE Statements

- The syntax `READ TABLE ... WHERE ...` searches for the first line that matches a `WHERE` condition.
- The value of `sy-tabix` is set when a line is found, while `sy-subrc` is set to either 0 or 4.
- The `WHERE` condition can use comparison and predicate expressions (see the code snippet comments below for examples).
- Syntax options: 
  - The read result must be specified before the `WHERE` condition.
  - The `TRANSPORTING NO FIELDS` and `USING KEY` additions are possible.
  - Dynamic `WHERE` conditions are possible.
- If a `READ TABLE` statement can be expressed using `WITH KEY`, this approach - instead of using a `WHERE` condition - is recommended as it is more performant. A syntax warning occurs but can be suppressed with the pragma `##read_where_ok`.
- For optimized searches with a `WHERE` condition:
  - No optimized search in standard tables without a secondary table key.
  - For sorted and hashed keys (sorted/hashed tables, secondary table keys), the search is optimized as described [here](https://help.sap.com/docs/abap-cloud/abap-keyword/itab-optimizing-where-condition), if specifications are transferable to a key access.

```abap
"Creating and populating demo internal tables
TYPES: BEGIN OF s_demo,
            comp1 TYPE i,
            comp2 TYPE c LENGTH 5,
            comp3 TYPE i,
            comp4 TYPE c LENGTH 5,
        END OF s_demo,
        t_type_so TYPE SORTED TABLE OF s_demo WITH UNIQUE KEY comp1 WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp3.

DATA(itab) = VALUE t_type_so( ( comp1 = 1 comp2 = 'lorem' comp3 = 30 comp4 = 'ipsum' )
                              ( comp1 = 2 comp2 = 'dolor' comp3 = 20 comp4 = 'sit' )
                              ( comp1 = 3 comp2 = 'amet' comp3 = 40 comp4 = 'hello' )
                              ( comp1 = 4 comp2 = 'world' comp3 = 50 comp4 = 'ABAP' )
                              ( comp1 = 5 comp2 = 'test' comp3 = 10 comp4 = '' ) ).

DATA wa TYPE s_demo.

*&---------------------------------------------------------------------*
*& WHERE condition with comparison expressions
*&---------------------------------------------------------------------*

"Examples: =/EQ, <>/NE, >/GT, </LT, >=,GE, <=/LE,
"          CO, CN, CA, NA, CS, NS, CP, NP,
"          [NOT] BETWEEN ... AND
"          [NOT] IN ranges_tables

READ TABLE itab INTO wa WHERE comp1 > 3.
ASSERT sy-tabix = 4.

"'or' also available in other lines in this component, but the first found line
"is returned (lines 1, 2, 4)
READ TABLE itab INTO wa WHERE comp2 CS 'or'.
ASSERT sy-tabix = 1.

"'d' occurs in lines 2, 4
READ TABLE itab INTO wa WHERE comp2 CS 'd'.
ASSERT sy-tabix = 2.

READ TABLE itab INTO wa WHERE comp2 CS 'd'.
ASSERT sy-tabix = 2.

*&---------------------------------------------------------------------*
*& WHERE condition with predicate expressions
*&---------------------------------------------------------------------*

"Examples: IS [NOT] INITIAL
"          IS [NOT] BOUND
"          IS [NOT] INSTANCE OF

READ TABLE itab INTO wa WHERE comp1 > 4 AND comp4 IS INITIAL.
ASSERT sy-tabix = 5.

*&---------------------------------------------------------------------*
*& WITH KEY instead of WHERE condition
*&---------------------------------------------------------------------*

"Syntax warning in READ TABLE ... WHERE ... statements
READ TABLE itab INTO wa WHERE comp4 IS INITIAL.
ASSERT sy-tabix = 5.

"For a better performance, the previous statement should be
"replaced by a READ TABLE ... WITH KEY ... statement.
READ TABLE itab INTO wa WITH KEY comp4 = ''.
ASSERT sy-tabix = 5.

"You can also suppress the syntax warning by a pragma.
READ TABLE itab INTO wa WHERE comp4 IS INITIAL ##read_where_ok.
ASSERT sy-tabix = 5.

*&---------------------------------------------------------------------*
*& Further additions
*&---------------------------------------------------------------------*

"TRANSPORTING NO FIELDS addition is possible
READ TABLE itab TRANSPORTING NO FIELDS WHERE comp2 CS 'd'.
ASSERT sy-tabix = 2.

"USING KEY addition
READ TABLE itab USING KEY primary_key INTO wa WHERE comp2 CS 't'.
ASSERT sy-tabix = 3.

READ TABLE itab USING KEY sk INTO wa WHERE comp3 > 40.
ASSERT sy-tabix = 5.

*&---------------------------------------------------------------------*
*& Excursions
*&---------------------------------------------------------------------*

"Note the comparison rules for character-like data types
READ TABLE itab INTO wa WHERE comp2 = 'lorem' ##read_where_ok.
ASSERT sy-tabix = 1.

"In the following case, the length of the comp2 value increased to match the
"length of the specified text field, i.e. the surplus characters from the right
"side text field are not truncated. As a consequence, the line is not found.

DATA(some_text) = 'loremXYZ'.

READ TABLE itab INTO wa WHERE comp2 = some_text ##read_where_ok.
ASSERT sy-tabix = 0 AND sy-subrc <> 0.

"When using READ TABLE ... WITH KEY ... the behavior is different. In that
"case, the surplus characters are truncated because of a conversion. Therefore,
"the following statement finds a line.
READ TABLE itab INTO wa WITH KEY comp2 = some_text.
ASSERT sy-tabix = 1 AND sy-subrc = 0.

"Note: The read target can only be placed before WHERE conditions.
"The following statements are not possible.
"READ TABLE itab WHERE comp2 CS 'd' INTO wa.
"READ TABLE itab WHERE comp2 CS 'd' TRANSPORTING NO FIELDS.

"READ TABLE ... WHERE ... statements can replace LOOP AT ... WHERE ...
"statements including EXIT.
LOOP AT itab INTO wa WHERE comp2 CS 'd'.
    ASSERT sy-tabix = 2.
    EXIT.
ENDLOOP.

*&---------------------------------------------------------------------*
*& Dynamic WHERE condition
*&---------------------------------------------------------------------*

"Character-like data objects or standard tables with character-like line type
"can be specified

DATA(dyn_where_cond_str) = `comp2 CS 'd'`.

READ TABLE itab INTO wa WHERE (dyn_where_cond_str).
ASSERT sy-tabix = 2.

DATA(dyn_where_cond_tab) = VALUE string_table( ( `comp2` ) ( `CS` ) ( `'d'` ) ).
READ TABLE itab INTO wa WHERE (dyn_where_cond_tab).
ASSERT sy-tabix = 2.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>


#### COMPARING and TRANSPORTING Additions: Comparing Fields and Specifying Fields for Transport

`... TRANSPORTING NO FIELDS`: It is only checked whether the line exists. No target area is specified. As mentioned above, the system fields are filled. 

```abap
DATA(stringtab) = VALUE string_table( ( `abc` ) ( `def` ) ( `ghi` ) ).

READ TABLE stringtab WITH KEY table_line = `def` TRANSPORTING NO FIELDS.
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 2.

READ TABLE stringtab WITH KEY table_line = `xyz` TRANSPORTING NO FIELDS.
ASSERT sy-subrc = 4.
ASSERT sy-tabix = 0.
```

`... TRANSPORTING ...`: Specifying fields to be transported. The addition cannot be used with the `ASSIGNING`
and `REFERENCE` additions.

```abap
TYPES: BEGIN OF demo_struc_tr,
          comp1 TYPE i,
          comp2 TYPE c LENGTH 3,
        END OF demo_struc_tr,
        ty_tab_demo_tr TYPE TABLE OF demo_struc_tr WITH EMPTY KEY.

DATA(it_tr) = VALUE ty_tab_demo_tr( ( comp1 = 1 comp2 = `abc` )
                                    ( comp1 = 2 comp2 = `def` ) ).

READ TABLE it_tr INTO DATA(line_tr) INDEX 1 TRANSPORTING comp2.
ASSERT line_tr-comp1 IS INITIAL.

"ALL FIELDS addition is available, explicitly stating that all fields
"should be transported.
READ TABLE it_tr INTO line_tr INDEX 1 TRANSPORTING ALL FIELDS.
```

`... COMPARING ...`:
- Can be used together with and in front of `TRANSPORTING ...`
- Compares specified components
- The `COMPARING ALL FIELDS` compares all components, `COMPARING NO FIELDS` compares no components
- Setting of `sy-subrc`: 0 is set if the content of compared components is identical,
  otherwise it is 2. Found lines are nevertheless assigned independently of the comparison.

```abap
TYPES: BEGIN OF demo_struc_compare,
          comp1 TYPE i,
          comp2 TYPE c LENGTH 3,
          comp3 TYPE string,
        END OF demo_struc_compare,
        ty_tab_demo_compare TYPE TABLE OF demo_struc_compare WITH EMPTY KEY.

DATA(it_compare) = VALUE ty_tab_demo_compare( ( comp1 = 1 comp2 = 'abc' comp3 = `zzz` )
                                              ( comp1 = 2 comp2 = 'def' comp3 = `yyy` )
                                              ( comp1 = 2 comp2 = 'ghi' comp3 = `yyy` ) ).

DO 3 TIMES.
  DATA(line_compare) = VALUE demo_struc_compare( comp1 = 1 ).
  READ TABLE it_compare INTO line_compare INDEX sy-index COMPARING comp1.
  CASE sy-index.
    WHEN 1.
      ASSERT sy-subrc = 0.
    WHEN 2.
      ASSERT sy-subrc = 2.
    WHEN 3.
      ASSERT sy-subrc = 2.
  ENDCASE.

  line_compare = VALUE demo_struc_compare( comp3 = `yyy` ).
  READ TABLE it_compare INTO line_compare INDEX sy-index COMPARING comp3 TRANSPORTING comp2 comp3.

  CASE sy-index.
    WHEN 1.
      ASSERT sy-subrc = 2.
      ASSERT line_compare-comp1 IS INITIAL.
    WHEN 2.
      ASSERT sy-subrc = 0.
      ASSERT line_compare-comp1 IS INITIAL.
    WHEN 3.
      ASSERT sy-subrc = 0.
      ASSERT line_compare-comp1 IS INITIAL.
  ENDCASE.
ENDDO.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

#### CASTING and ELSE UNASSIGN Additions when Specifying Field Symbols as Target Areas

```abap
TYPES c3 TYPE c LENGTH 3.
TYPES ty_tab_casting TYPE TABLE OF c3 WITH EMPTY KEY.
DATA(it_casting) = VALUE ty_tab_casting( ( 'abc' ) ( 'def' ) ).

"Field symbol created inline (i.e. with the generic type 'data' implicitly)
"In this case, the CASTING and ELSE UNASSIGN additions are not available.
READ TABLE it_casting ASSIGNING FIELD-SYMBOL(<a>) INDEX 1.

"******* CASTING addition *******
"To use the addition, the field symbol must be either completely typed, or
"typed with one of the generic built-in ABAP types c, n, p, or x.
TYPES c2 TYPE c LENGTH 2.
FIELD-SYMBOLS <b> TYPE c2.

READ TABLE it_casting ASSIGNING <b> CASTING INDEX 2.
ASSERT <b> = 'de'.

"******* ELSE UNASSIGN addition *******
"The field symbol is unassigned if no table line is found. The addition
"can be used together with the CASTING addition.
"The following example loops 3 times across an internal table that has
"two lines. The sy-index value is used as the index value of the READ TABLE
"statement. The example demonstrates that when a line is not found, the field
"symbol is unassigned. In case of the first READ TABLE statement that does not
"specify ELSE UNASSIGN, the field symbol remains assigned.

FIELD-SYMBOLS <c> TYPE c2.
DO 3 TIMES.
  READ TABLE it_casting ASSIGNING FIELD-SYMBOL(<d>) INDEX sy-index.
  READ TABLE it_casting ASSIGNING FIELD-SYMBOL(<e>) ELSE UNASSIGN INDEX sy-index.
  READ TABLE it_casting ASSIGNING <c> CASTING ELSE UNASSIGN INDEX sy-index.
  IF sy-index = 3.
    ASSERT <d> = `def`.
    ASSERT <e> IS NOT ASSIGNED.
    ASSERT <c> IS NOT ASSIGNED.
  ENDIF.
ENDDO.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

#### BINARY SEARCH Addition: Optimized Read Access When Specifying Free Keys

You may stumble on the `BINARY SEARCH` addition to `READ TABLE` statements for an optimized access. However, it is recommended to use sorted tables or secondary table keys for an optimized access. Find information and an example in the expandable section below.

```abap
READ TABLE itab WITH KEY ... BINARY SEARCH ...
```


<details>
  <summary>🟢 Click to expand for more information and a code example</summary>
  <!-- -->

- `READ TABLE` without `BINARY SEARCH`: Table is accessed linearly
- `READ TABLE` with `BINARY SEARCH`: Table is accessed using a binary search 
  - Using the `BINARY SEARCH` addition is particularly more efficient for larger tables when accessing data often. 
  - The table must be sorted in ascending order based on the keys being searched. 
  - `BINARY SEARCH` is suitable for standard tables that do not have a secondary key defined and when you need to make multiple read accesses to the table (however, note the costs of a previous sorting)  
  - `BINARY SEARCH` can only be used with index tables and not with hashed tables. If the table is a sorted table and the read access uses a free key, the addition can only be applied when the initial part of the table key is specified. I.e. if key components are `a`, `b`, and `c`, the addition can be used by specifying `a` alone, `a` and `b`, or `a`, `b`, and `c`. However, it means that the syntax can be specified without errors. The `BINARY SEARCH` specifiation has no effect and is redundant. Syntactically not possible with `BINARY SEARCH` (for example): `b` and `c` without `a`, or any other non-key component (because it cannot be sorted according to the non-key component). 
- Depending on the number of times you need to access the internal table, it is recommended to work with sorted tables or tables with secondary keys. If you only need to read one or a few data sets, consider the administrative costs of setting up the index.
- Note: The `BINARY SEARCH` addition is not available for table expressions. If `KEY ...` is specified, an optimized search is performed by default. There are no performance differences between using the `READ TABLE` statement and table expressions.

To try out the following example, create a demo class named `zcl_demo_abap` and paste the code into it. After activation, choose *F9* in ADT to execute the class. The example is set up to display output in the console.

The example includes multiple reads on standard internal tables using a `READ TABLE` statement ...
- without `BINARY SEARCH` by applying a sorting of the table a) every time (as anti-pattern) and b) only once (the assumption is that after sorting once, only read accesses follow). 
- with `BINARY SEARCH` (by applying a sorting of the table a) every time (as anti-pattern) and b) only once (the assumption is that after sorting once, only read accesses follow).
- with a secondary table key whose components correspond to free key used in the previous statements.

The total runtime of multiple reads is determined to have a more representative runtime evaluation. The example is intended to demonstrate the performance gain using the `BINARY SEARCH` addition (and also using a secondary table key - the recommended approach). Particularly, the result using `BINARY SEARCH` and `SORT` applied only once as well as the reads using the secondary table key should be relatively fast. Regarding the example setup and the disclaimer, see the [Exploring Read Access Performance with Internal Tables](#exploring-read-access-performance-with-internal-tables) section.

```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.

  PRIVATE SECTION.

    METHODS:
      no_binary_search_sort_always RETURNING VALUE(result) TYPE decfloat34,
      no_binary_search_sort_once RETURNING VALUE(result) TYPE decfloat34,
      with_binary_search_sort_always RETURNING VALUE(result) TYPE decfloat34,
      with_binary_search_sort_once RETURNING VALUE(result) TYPE decfloat34,
      with_secondary_table_key RETURNING VALUE(result) TYPE decfloat34.

    TYPES:
      BEGIN OF s,
        comp1  TYPE c LENGTH 10,
        comp2  TYPE c LENGTH 10,
        comp3  TYPE c LENGTH 10,
        comp4  TYPE c LENGTH 10,
        comp5  TYPE c LENGTH 10,
        comp6  TYPE c LENGTH 10,
        comp7  TYPE c LENGTH 10,
        comp8  TYPE c LENGTH 10,
        comp9  TYPE c LENGTH 10,
        comp10 TYPE c LENGTH 10,
      END OF s.

    TYPES key_char TYPE c LENGTH 10.

    TYPES:
      BEGIN OF s_batch_range,
        batch_from TYPE i,
        batch_to   TYPE i,
      END OF s_batch_range.

    TYPES:
      BEGIN OF s_table_info,
        method_name           TYPE string,
        median_runtime_per_op TYPE decfloat34,
        relative_to_min       TYPE decfloat34,
        ops                   TYPE i,
        description           TYPE string,
      END OF s_table_info,
      tt_table_info TYPE STANDARD TABLE OF s_table_info WITH EMPTY KEY.

    METHODS:
      baseline_loop_only,
      prepare IMPORTING table_info TYPE s_table_info,
      build_keys,
      store_runtime IMPORTING high TYPE utclong
                              low  TYPE utclong,
      get_median_runtime RETURNING VALUE(median_runtime) TYPE decfloat34,
      write_section      IMPORTING out  TYPE REF TO if_oo_adt_classrun_out
                                   text TYPE string.

    DATA itab_content     TYPE TABLE OF s WITH EMPTY KEY.

    "Table with empty primary table key
    DATA itab_std TYPE STANDARD TABLE OF s WITH EMPTY KEY.
    "Table with empty primary table key, secondary table key specified
    DATA itab_sec TYPE STANDARD TABLE OF s WITH EMPTY KEY
                                           WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp1.

    DATA runtime_tab      TYPE TABLE OF decfloat34     WITH EMPTY KEY.
    DATA keys             TYPE TABLE OF key_char        WITH EMPTY KEY.
    DATA batch_ranges     TYPE TABLE OF s_batch_range   WITH EMPTY KEY.
    DATA t_table_info     TYPE tt_table_info.

    CONSTANTS: table_lines TYPE i VALUE 5000,
               reads       TYPE i VALUE 1000,
               repetitions TYPE i VALUE 5.

    METHODS relative_to_min_calc CHANGING tab TYPE tt_table_info.
ENDCLASS.


CLASS zcl_demo_abap IMPLEMENTATION.

  METHOD if_oo_adt_classrun~main.
    DATA key TYPE key_char.
    DO table_lines TIMES.
      key = sy-index.
      INSERT VALUE s( comp1 = key comp2 = key comp3 = key comp4 = key comp5 = key
                      comp6 = key comp7 = key comp8 = key comp9 = key comp10 = key )
             INTO TABLE itab_content.
    ENDDO.

    build_keys( ).

    DO repetitions TIMES.
      DATA(ts_base) = utclong_current( ).
      baseline_loop_only( ).
      store_runtime( high = utclong_current( ) low = ts_base ).
    ENDDO.
    DATA(loop_overhead_us) = round( val = get_median_runtime( ) / reads * 1000000 dec = 4 ).

    t_table_info = VALUE #(
      ( method_name = `no_binary_search_sort_always`
        ops = reads description = `READ TABLE with a free key, without the BINARY SEARCH addition, SORT always applied` )
      ( method_name = `no_binary_search_sort_once`
        ops = reads description = `READ TABLE with a free key, without the BINARY SEARCH addition, SORT applied once` )
      ( method_name = `with_binary_search_sort_always`
        ops = reads description = `READ TABLE with a free key, with BINARY SEARCH addition, SORT always applied` )
      ( method_name = `with_binary_search_sort_once`
        ops = reads description = `READ TABLE with a free key, with BINARY SEARCH addition, SORT applied once` )
      ( method_name = `with_secondary_table_key`
        ops = reads description = `READ TABLE and a secondary table key that corresponds to the free key in the other table` )
      ).

    LOOP AT t_table_info REFERENCE INTO DATA(info).
      info->method_name = to_upper( info->method_name ).
      DO repetitions TIMES.
        prepare( info->* ).
        DATA(ts1) = utclong_current( ).
        CALL METHOD (info->method_name).
        store_runtime( high = utclong_current( ) low = ts1 ).
      ENDDO.
      info->median_runtime_per_op = round( val = get_median_runtime( ) / info->ops * 1000000 dec = 4 ).
    ENDLOOP.

    write_section( out = out text = `Results sorted by runtime (median of 5 batches, microseconds per operation)` ).
    out->write( |Note: Loop overhead per read without table access (for orientation): { loop_overhead_us } microseconds| ).
    out->write( |\n| ).
    out->write( |\n| ).
    relative_to_min_calc( CHANGING tab = t_table_info ).
    out->write( t_table_info ).
  ENDMETHOD.

  METHOD build_keys.
    DATA(gap) = table_lines DIV reads.
    DATA pool TYPE STANDARD TABLE OF i WITH EMPTY KEY.
    DO reads TIMES.
      APPEND ( sy-index - 1 ) * gap + 1 TO pool.
    ENDDO.

    DATA(rng) = cl_abap_random_int=>create( seed = 42 min = 1 max = reads ).
    DATA(swaps) = reads * 2.
    DO swaps TIMES.
      DATA(i) = rng->get_next( ).
      DATA(j) = rng->get_next( ).
      DATA(tmp) = pool[ i ].
      pool[ i ] = pool[ j ].
      pool[ j ] = tmp.
    ENDDO.

    DATA key TYPE key_char.
    DO reads TIMES.
      key = pool[ sy-index ].
      APPEND key TO keys.
      APPEND VALUE s_batch_range( batch_from = ( sy-index - 1 ) * 5 + 1
                                  batch_to   = sy-index * 5 ) TO batch_ranges.
    ENDDO.
  ENDMETHOD.

  METHOD prepare.
    FREE: itab_std, itab_sec.
    itab_std = itab_content.
    itab_sec = itab_content.
  ENDMETHOD.

  METHOD store_runtime.
    cl_abap_utclong=>diff( EXPORTING high = high low = low IMPORTING seconds = DATA(seconds) ).
    APPEND seconds TO runtime_tab.
  ENDMETHOD.

  METHOD get_median_runtime.
    SORT runtime_tab BY table_line ASCENDING.
    median_runtime = runtime_tab[ ( lines( runtime_tab ) + 1 ) DIV 2 ].
    CLEAR runtime_tab.
  ENDMETHOD.

  METHOD write_section.
    out->write( |\n| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |*& { text }| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |\n| ).
  ENDMETHOD.

  METHOD baseline_loop_only.
    LOOP AT keys INTO DATA(idx_char).
    ENDLOOP.
  ENDMETHOD.

  METHOD relative_to_min_calc.

    IF tab IS INITIAL.
      RETURN.
    ENDIF.

    SORT tab BY median_runtime_per_op ASCENDING.

    DATA(min_runtime) = tab[ 1 ]-median_runtime_per_op.
    LOOP AT tab REFERENCE INTO DATA(item).
      item->relative_to_min = round( val = item->median_runtime_per_op / min_runtime dec = 2 ).
    ENDLOOP.

  ENDMETHOD.

  METHOD no_binary_search_sort_always.
    LOOP AT keys INTO DATA(idx_char).
      SORT itab_std BY comp1.
      READ TABLE itab_std WITH KEY comp1 = idx_char TRANSPORTING NO FIELDS.
    ENDLOOP.
  ENDMETHOD.

  METHOD no_binary_search_sort_once.
    LOOP AT keys INTO DATA(idx_char).
      IF sy-tabix = 1.
        SORT itab_std BY comp1.
      ENDIF.
      READ TABLE itab_std WITH KEY comp1 = idx_char TRANSPORTING NO FIELDS.
    ENDLOOP.
  ENDMETHOD.

  METHOD with_binary_search_sort_always.
    LOOP AT keys INTO DATA(idx_char).
      SORT itab_std BY comp1.
      READ TABLE itab_std WITH KEY comp1 = idx_char BINARY SEARCH TRANSPORTING NO FIELDS.
    ENDLOOP.
  ENDMETHOD.

  METHOD with_binary_search_sort_once.
    LOOP AT keys INTO DATA(idx_char).
      IF sy-tabix = 1.
        SORT itab_std BY comp1.
      ENDIF.
      READ TABLE itab_std WITH KEY comp1 = idx_char BINARY SEARCH TRANSPORTING NO FIELDS.
    ENDLOOP.
  ENDMETHOD.

  METHOD with_secondary_table_key.
    LOOP AT keys INTO DATA(idx_char).
      READ TABLE itab_sec WITH TABLE KEY sk COMPONENTS comp1 = idx_char TRANSPORTING NO FIELDS.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.
```

</details>


### Exploring READ TABLE Statements and Table Expressions

Expand the following collapsible section for example code. To try it out, create a demo class named `zcl_demo_abap`. If it already exists, reuse it. Otherwise, create a new class with a different name. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. 
The example is not set up to display output in the console. You may want to set a break point at the first position possible and walk through the example in the debugger. This will allow you to double-click on data objects and observe how the different statements affect their contents.

<details>
  <summary>🟢 Click to expand for example code</summary>
  <!-- -->

```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.

ENDCLASS.



CLASS zcl_demo_abap IMPLEMENTATION.

  METHOD if_oo_adt_classrun~main.

    "Creating and populating an internal table
    TYPES: BEGIN OF st_h,
             a TYPE i,
             b TYPE c LENGTH 2,
             c TYPE string,
           END OF st_h,
           ty_tab_f TYPE SORTED TABLE OF st_h WITH UNIQUE KEY a WITH NON-UNIQUE SORTED KEY sk COMPONENTS b.

    DATA(it_j) = VALUE ty_tab_f( ( a = 1 b = 'zz' c = `B` )
                                 ( a = 2 b = 'xx' c = `D` )
                                 ( a = 3 b = 'yy' c = `F` ) ).

    "******* 1) Reading a single line by index: READ TABLE statements  *******

    DATA struc_e TYPE st_h.
    "In the following example ...
    "- a work area is specified as target area.
    "- USING KEY is not specified, i.e. the primary table index is used by default.
    READ TABLE it_j INTO struc_e INDEX 2.

    "Reading into a work area that is created inline
    READ TABLE it_j INTO DATA(struc_f) INDEX 3.

    "Specifying other target areas: Field symbols and data reference variables
    "Here, the target areas are created inline
    READ TABLE it_j ASSIGNING FIELD-SYMBOL(<fs_c>) INDEX 1.
    READ TABLE it_j REFERENCE INTO DATA(dref_c) INDEX 1.

    "******* USING KEY addition *******
    "Reading by index and specifying which table index to use

    "In the following example, the primary key is specified explicitly and
    "addressed using the default name primary_key. It has the same effect
    "as the statement below because the primary table index is used by
    "default.
    READ TABLE it_j INTO struc_e INDEX 1 USING KEY primary_key.
    READ TABLE it_j INTO struc_e INDEX 1.

    "Specifying the secondary key to use the secondary table index
    READ TABLE it_j INTO struc_e INDEX 1 USING KEY sk.

    "Using alias names
    DATA it_j_alias TYPE SORTED TABLE OF st_h
     WITH UNIQUE KEY primary_key ALIAS pk COMPONENTS a
     WITH NON-UNIQUE SORTED KEY sk ALIAS sk_alias COMPONENTS b.

    it_j_alias = it_j.
    READ TABLE it_j_alias INTO struc_e INDEX 1 USING KEY pk.
    READ TABLE it_j_alias INTO struc_e INDEX 1 USING KEY sk_alias.
    "The following examples use the other key names
    READ TABLE it_j_alias INTO struc_e INDEX 1 USING KEY primary_key.
    READ TABLE it_j_alias INTO struc_e INDEX 1 USING KEY sk.

    "******* Excursion: System field setting with READ TABLE statements *******
    "Checking if a line is found and stored in the target area

    READ TABLE it_j INTO struc_e INDEX 999.
    IF sy-subrc = 0.
      ...
    ELSE.
      ... "This branch is executed in the example since the line is not found.
      ASSERT sy-tabix = 0.
    ENDIF.

    READ TABLE it_j INTO struc_e INDEX 1.
    ASSERT sy-subrc = 0.
    ASSERT sy-tabix = 1.

    "******* 2) Reading a single line by index: Table expressions *******

    "Many of the following examples show the assignment of a line
    "using a table expression that is specified on the right side
    "of an assignment.
    "The target area is declared inline on the left side of an assignment.
    DATA(struc_g) = it_j[ 1 ].

    "If a table line is not found, a catchable exception is raised. It can
    "be caught in a TRY control structure.
    TRY.
        struc_g = it_j[ 999 ].
      CATCH cx_sy_itab_line_not_found.
    ENDTRY.

    "Table expression on the left side of an assignment
    "The following example does not work since the example is a key table.
    "it_j[ 1 ] = VALUE #( ).

    "Creating and populating a table without a key
    DATA it_j_no_key TYPE TABLE OF st_h WITH EMPTY KEY.
    it_j_no_key = VALUE #( ( a = 1 b = 'a' c = `b` )
                           ( a = 2 b = 'c' c = `d` )
                           ( a = 3 b = 'e' c = `f` ) ).

    it_j_no_key[ 1 ] = VALUE #( b = 'z' ).
    ASSERT it_j_no_key[ 1 ]-a IS INITIAL.
    ASSERT it_j_no_key[ 1 ]-b = 'z'.
    ASSERT it_j_no_key[ 1 ]-c IS INITIAL.

    it_j_no_key[ 2 ]-b = 'x'.
    it_j_no_key[ 3 ] = VALUE #( ).
    ASSERT it_j_no_key[ 3 ] IS INITIAL.

    "******* KEY addition *******
    "Reading by index and specifying which table index to use

    "Primary key's default name
    struc_g = it_j_alias[ KEY primary_key INDEX 1 ].
    "Primary key alias
    struc_g = it_j_alias[ KEY pk INDEX 1 ].
    "Secondary key
    struc_g = it_j_alias[ KEY sk INDEX 1 ].
    "Secondary key alias
    struc_g = it_j_alias[ KEY sk_alias INDEX 1 ].

    "******* Excursion: Other ways of assignments with table expressions *******
    "The examples only read by index. Reading by keys is also possible.

    "Assigning a line read by index to a field symbol
    FIELD-SYMBOLS <fs_d> TYPE st_h.
    ASSIGN it_j[ 1 ] TO <fs_d>.
    "The field symbol created inline has a generic type
    ASSIGN it_j[ 1 ] TO FIELD-SYMBOL(<fs_d_inl>).

    "Copying a table line via a table expression and embedding it in a
    "constructor expression
    struc_g = VALUE #( it_j[ 3 ] ).

    "Reading into data reference variable using the REF operator
    DATA(dref_d) = REF #( it_j[ 2 ] ).

    "******* OPTIONAL/DEFAULT additions *******
    "OPTIONAL: The default value is an initial data object with the data type
    DATA(struc_h) = VALUE #( it_j[ 999 ] OPTIONAL ).
    ASSERT struc_h = VALUE st_h( ).

    "DEFAULT: Specifying a default value for table lines not found
    "This value must be convertible to the type of the table expression.
    "It can also be a table expression.
    struc_h = VALUE #( it_j[ 999 ] DEFAULT it_j[ 1 ] ).
    struc_h = VALUE #( it_j[ 999 ] DEFAULT VALUE st_h( c = `null` ) ).

**********************************************************************

    "******* 1) Reading a single line using table keys: READ TABLE statements  *******

    "Creating and populating a demo internal table
    TYPES: BEGIN OF st_i,
             num  TYPE i,
             str  TYPE string,
             char TYPE c LENGTH 2,
           END OF st_i.

    DATA it_k TYPE SORTED TABLE OF st_i
      WITH NON-UNIQUE KEY primary_key ALIAS pk COMPONENTS num
      WITH NON-UNIQUE SORTED KEY sec_key ALIAS sk COMPONENTS char.

    it_k = VALUE #( ( num = 1 str = `A` char = 'zz' )
                    ( num = 2 str = `C` char = 'yy' )
                    ( num = 3 str = `E` char = 'xx' ) ).

    "The following examples use a work area as target. Other target areas are
    "possible.

    "Primary table key
    READ TABLE it_k INTO DATA(struc_i) WITH TABLE KEY primary_key COMPONENTS num = 3.
    "Primary table key alias
    READ TABLE it_k INTO struc_i WITH TABLE KEY pk COMPONENTS num = 2.
    "Secondary table key
    READ TABLE it_k INTO struc_i WITH TABLE KEY sec_key COMPONENTS char = 'xx'.
    "Secondary table key alias
    READ TABLE it_k INTO struc_i WITH TABLE KEY sk COMPONENTS char = 'yy'.

    "Reading a line based on keys specified in a work area
    "It is a work area containing primary and secondary table key values.
    "the line type must be compatible to the internal table.
    TYPES st_j LIKE LINE OF it_k.
    DATA(pr_key) = VALUE st_j( num = 1 ).
    DATA(sec_key) = VALUE st_j( char = 'yy' ).

    READ TABLE it_k FROM pr_key INTO struc_i.

    "If USING KEY is not specified, the primary table key is used by default.
    "Explicitly specifying the primary table key
    READ TABLE it_k FROM pr_key USING KEY primary_key INTO struc_i.
    "Primary table key alias
    READ TABLE it_k FROM pr_key USING KEY pk INTO struc_i.
    "Secondary table key
    READ TABLE it_k FROM sec_key USING KEY sec_key INTO struc_i.
    "Secondary table key alias
    READ TABLE it_k FROM sec_key USING KEY sk INTO struc_i.

    "******* 2) Reading a single line using table keys: Table expressions *******

    "The addition COMPONENTS is optional. Therefore, the statement below
    "has the same effect.
    "Explicitly specifying the primary table key
    struc_i = it_k[ KEY primary_key COMPONENTS num = 1 ].
    struc_i = it_k[ KEY primary_key num = 1 ].

    "Primary table key alias
    struc_i = it_k[ KEY pk num = 2 ].
    "Secondary table key
    struc_i = it_k[ KEY sec_key char = 'xx' ].
    "Secondary table key alias
    struc_i = it_k[ KEY sk char = 'zz' ].

**********************************************************************

    "Reading a single line using a free key
    "Note: Instead if READ TABLE ... WITH TABLE KEY ..., it is ... WITH KEY.

    READ TABLE it_k INTO DATA(struc_j) WITH KEY str = `A`.
    struc_j = it_k[ str = `C` ].

**********************************************************************

    "Examples for addressing individual components of read lines
    "The assertions emphasize the difference of work areas and field
    "symbols/data reference variables as target areas. Modifying the
    "contents of the field symbols/data reference variables means
    "modifying the internal table content.

    DATA(comp_a) = it_k[ str = `C` ]-num.

    READ TABLE it_k INTO DATA(struc_k) WITH KEY str = `A`.
    struc_k-num = 123.
    ASSERT NOT it_k[ str = `C` ]-num = 123.
    DATA(comp_b) = struc_k-num.

    READ TABLE it_k ASSIGNING FIELD-SYMBOL(<fs_e>) WITH KEY str = `C`.
    "Note: The example table is a sorted table with 'num' as part of
    "a unique key. The field value cannot be modified.
    "<fs_e>-num = 123.
    <fs_e>-char = 'hi'.
    ASSERT it_k[ str = `C` ]-char = 'hi'.
    DATA(comp_c) = <fs_e>-char.

    READ TABLE it_k REFERENCE INTO DATA(dref_e) WITH KEY str = `E`.
    dref_e->char = '##'.
    ASSERT it_k[ str = `E` ]-char = '##'.
    DATA(comp_d) = dref_e->num.

    "It is also possible to specify the dereferencing operator together
    "with the component selector.
    DATA(comp_e) = dref_e->*-char.

**********************************************************************

    "Excursion: Using ASSIGN statements to assign to field symbols

    TYPES ty_tab_h TYPE TABLE OF st_i WITH EMPTY KEY.
    DATA(it_l) = VALUE ty_tab_h( ( num = 1 str = `A` char = 'zz' )
                                 ( num = 2 str = `C` char = 'yy' )
                                 ( num = 3 str = `E` char = 'xx' ) ).

    FIELD-SYMBOLS <fs_f> TYPE st_i-num.
    ASSIGN it_l[ str = `C` ]-num TO <fs_f>.
    <fs_f> = 99.
    ASSERT it_l[ str = `C` ]-num = 99.

    FIELD-SYMBOLS <fs_g> TYPE st_i-char.
    ASSIGN it_l[ str = `C` ]-char TO <fs_g>.
    <fs_g> = 'aa'.

    "Field symbol created inline
    ASSIGN <fs_g> TO FIELD-SYMBOL(<fs_h>).
    <fs_h> = 'bb'.

    READ TABLE it_l REFERENCE INTO DATA(dref_f) WITH KEY str = `E`.
    ASSIGN dref_f->char TO FIELD-SYMBOL(<fs_i>).
    <fs_i> = 'cc'.

    "The following example use the generic type any so that anything
    "can be assigned.
    FIELD-SYMBOLS <fs_j> TYPE any.

    "Assigning component
    ASSIGN it_l[ str = `C` ]-num TO <fs_j>.
    <fs_j> = 123.

    "Assigning line
    ASSIGN it_l[ str = `C` ] TO <fs_j>.
    <fs_j> = VALUE st_i( num = 789 str = `U` char = 'vv' ).

    "Assigning the entire table
    ASSIGN it_l TO <fs_j>.
    <fs_j> = VALUE ty_tab_h( ( num = 1 str = `AB` char = 'ap' ) ).

**********************************************************************

    "COMPARING / TRANSPORTING additions to READ TABLE statements
    "Comparing fields and specifying fields to be transported

    DATA(it_m) = VALUE ty_tab_h( ( num = 1 str = `Z` char = '##' )
                                 ( num = 2 str = `Y` char = 'yy' )
                                 ( num = 3 str = `X` char = '##' )
                                 ( num = 4 str = `W` char = 'ww' )
                                 ( num = 5 str = `W` char = '##' )
                                 ( num = 6 str = `V` char = '##' )
                                 ( num = 7 str = `V` char = '##' )
                                 ( num = 7 str = `V` char = '##' )
                                 ( num = 8 str = `V` char = 'vv' ) ).

    "******* TRANSPORTING NO FIELDS addition *******
    "It is only checked whether the line exists. No target area is specified.
    "The system fields sy-subrc and sy-tabix are filled. Check also the
    "line_exists and line_index functions.

    READ TABLE it_m WITH KEY str = `X` TRANSPORTING NO FIELDS.
    ASSERT sy-subrc = 0.
    DATA(sysubrc) = sy-subrc.
    ASSERT sy-tabix = 3.
    DATA(sytabix) = sy-tabix.

    READ TABLE it_m WITH KEY str = `nope` TRANSPORTING NO FIELDS.
    ASSERT sy-subrc = 4.
    ASSERT sy-tabix = 0.

    "******* TRANSPORTING ... addition *******
    "Specifying fields to be transported; cannot be used with the ASSIGNING
    "and REFERENCE additions

    READ TABLE it_m INTO DATA(struc_l) INDEX 1 TRANSPORTING num char.
    ASSERT struc_l-str IS INITIAL.

    "If ALL FIELDS is specified, all fields are assigned, which corresponds to the
    "example below.
    READ TABLE it_m INTO struc_l INDEX 1 TRANSPORTING ALL FIELDS.
    READ TABLE it_m INTO struc_l INDEX 1.

    "******* COMPARING addition *******
    "- Can be used together with and in front of TRANSPORTING ...
    "- Compares the specified components
    "- ALL FIELDS compares all components, NO FIELDS compares no components
    "- Setting of sy-subrc: 0 is set if the content of compared components is identical,
    "  otherwise it is 2. Found lines are nevertheless assigned independently of the comparison.

    "The following examples use a WHILE loop to read all table lines (sy-index represents the
    "index value of the primary table index) into a work area.
    "The work area is filled before the read for the comparison. Depending on the comparison
    "result (by checking the sy-subrc value), the lines are added to different internal tables
    "for demonstration purposes. In addition, the 'num' component value is added to a string.
    "The examples explore several syntax options.

    DATA struc_m LIKE LINE OF it_m.
    DATA it_n LIKE it_m.
    DATA it_o LIKE it_m.
    DATA nums_subrc_0 TYPE string.
    DATA nums_subrc_2 TYPE string.
    DATA(subrc) = 0.

    "Specifying ALL FIELDS
    WHILE subrc = 0.
      DATA(idx) = sy-index.
      struc_m = VALUE #( num = 7 str = `V` char = '##' ).
      READ TABLE it_m INTO struc_m INDEX idx COMPARING ALL FIELDS TRANSPORTING ALL FIELDS.
      subrc = COND #( WHEN sy-subrc = 0 THEN 0 ELSE sy-subrc ).
      IF subrc = 0.
        APPEND struc_m TO it_n.
        nums_subrc_0 &&= struc_m-num.
      ELSEIF subrc = 2.
        APPEND struc_m TO it_o.
        nums_subrc_2 &&= struc_m-num.
        subrc = 0.
      ELSE.
        EXIT.
      ENDIF.
    ENDWHILE.

    ASSERT nums_subrc_0 = `77`.
    ASSERT nums_subrc_2 = `1234568`.
    CLEAR: subrc, struc_m, it_n, it_o, nums_subrc_0, nums_subrc_2.

    "Specifying specific fields for the comparison and transport
    WHILE subrc = 0.
      idx = sy-index.
      struc_m = VALUE #( num = 1234 str = `NOPE` char = '##' ).
      READ TABLE it_m INTO struc_m INDEX idx COMPARING char TRANSPORTING num.
      subrc = COND #( WHEN sy-subrc = 0 THEN 0 ELSE sy-subrc ).
      IF subrc = 0.
        APPEND struc_m TO it_n.
        nums_subrc_0 &&= struc_m-num.
      ELSEIF subrc = 2.
        APPEND struc_m TO it_o.
        nums_subrc_2 &&= struc_m-num.
        subrc = 0.
      ELSE.
        EXIT.
      ENDIF.
    ENDWHILE.

    ASSERT nums_subrc_0 = `135677`.
    ASSERT nums_subrc_2 = `248`.
    CLEAR: subrc, struc_m, it_n, it_o, nums_subrc_0, nums_subrc_2.

    WHILE subrc = 0.
      idx = sy-index.
      struc_m = VALUE #( num = 9999 char = '##' str = `V` ).
      READ TABLE it_m INTO struc_m INDEX idx COMPARING char str TRANSPORTING num.
      subrc = COND #( WHEN sy-subrc = 0 THEN 0 ELSE sy-subrc ).
      IF subrc = 0.
        APPEND struc_m TO it_n.
        nums_subrc_0 &&= struc_m-num.
      ELSEIF subrc = 2.
        APPEND struc_m TO it_o.
        nums_subrc_2 &&= struc_m-num.
        subrc = 0.
      ELSE.
        EXIT.
      ENDIF.
    ENDWHILE.

    ASSERT nums_subrc_0 = `677`.
    ASSERT nums_subrc_2 = `123458`.

**********************************************************************
    "CASTING / ELSE UNASSIGN additions to READ TABLE statements
    "Additions when assigning the read result to a field symbol

    TYPES c3 TYPE c LENGTH 3.
    TYPES ty_tab_g TYPE TABLE OF c3 WITH EMPTY KEY.
    DATA(itq) = VALUE ty_tab_g( ( 'abc' ) ( 'def' ) ).

    "Field symbol created inline (i.e. with the generic type 'data' implicitly)
    "In this case, the CASTING and ELSE UNASSIGN additions are not available.
    READ TABLE itq ASSIGNING FIELD-SYMBOL(<fs_k>) INDEX 1.

    "******* CASTING addition *******
    "To use the addition, the field symbol must be either completely typed, or
    "typed with one of the generic built-in ABAP types c, n, p, or x.
    TYPES c2 TYPE c LENGTH 2.
    FIELD-SYMBOLS <fs_l> TYPE c2.

    READ TABLE itq ASSIGNING <fs_l> CASTING INDEX 2.
    ASSERT <fs_l> = 'de'.

    "******* ELSE UNASSIGN addition *******
    "The field symbol is unassigned if no table line is found. The addition
    "can be used together with the CASTING addition.
    "The following example loops 3 times across an internal table that has
    "two lines. The sy-index value is used as the index value of the READ TABLE
    "statement. The example demonstrates that when a line is not found, the field
    "symbol is unassigned. In case of the first READ TABLE statement that does not
    "specify ELSE UNASSIGN, the field symbol remains assigned.

    DATA string_a TYPE string.
    FIELD-SYMBOLS <fs_o> TYPE c2.
    DO 3 TIMES.
      READ TABLE itq ASSIGNING FIELD-SYMBOL(<fs_m>) INDEX sy-index.
      READ TABLE itq ASSIGNING FIELD-SYMBOL(<fs_n>) ELSE UNASSIGN INDEX sy-index.
      READ TABLE itq ASSIGNING <fs_o> CASTING ELSE UNASSIGN INDEX sy-index.
      IF sy-index = 3.
        ASSERT <fs_m> = `def`.
        ASSERT <fs_n> IS NOT ASSIGNED.
        ASSERT <fs_o> IS NOT ASSIGNED.
      ENDIF.
    ENDDO.
  ENDMETHOD.
ENDCLASS.
```
</details>    

<p align="right"><a href="#top">⬆️ back to top</a></p>


## Accessing Single Table Lines via Table Expressions

This section - previous sections also covered them - provides a summary of the use of table expressions.

- Table expressions typically use the name of an internal table followed by square brackets with content `[ ... ]`, specifying a table line.
- They allow read and write access to internal tables at various positions.
- These expressions are a concise form of `READ TABLE` statements, enabling read and write operations in operand positions.
  - Unlike `READ TABLE`, table expressions do not change the `sy-tabix` system field (except with `ASSIGN`).
- After the brackets, you can specify chaining (component and object component selectors or additional square brackets). Without chaining, the entire line is respected.
- Note that not found lines raise the catchable exception `CX_SY_ITAB_LINE_NOT_FOUND`.

The following table demonstrates a selection of subjects where table expressions are applicable. Note that the demo tables from the first table line are relevant for most of the code snippets in this section.
Find the entire example in an expandable section below.

<table>
<tr>
<td> Subject </td> <td> Details/Code Snippet </td>
</tr>

<tr>
<td> Reading table lines by index </td>
<td>

- When only specifying the index number in the square brackets, it means referring to the primary table index.
- In this case, the internal table must be an index table.
- Using the `KEY ... INDEX ...` addition, you can specify the table index explicitly. Either use the predefined name `primary_key` for the primary key explicitly (or an alias name, if specified), or the secondary key name (or an alias name, if specified).
- The `KEY` addition here works like `USING KEY` in `READ TABLE` statements.
- Note that the demo internal tables in the snippet are used in the following examples of the section. 

<br>

``` abap
"Creating and populating demo internal tables
TYPES: BEGIN OF s_demo,
         comp1 TYPE i,
         comp2 TYPE i,
         comp3 TYPE i,
         comp4 TYPE c LENGTH 3,
       END OF s_demo,
       "Naming 'logic': pr1c = primary key with 1 component, sk2c = secondary key with 2 components
       tt_so_pr1c_so_sk2c       TYPE SORTED TABLE OF s_demo WITH UNIQUE KEY comp1 WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp2 comp3,
       tt_so_pr2c_so_sk1c       TYPE SORTED TABLE OF s_demo WITH UNIQUE KEY comp1 comp2 WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp3,
       tt_ha_pr1c_so_sk2c       TYPE HASHED TABLE OF s_demo WITH UNIQUE KEY comp1 WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp2 comp3,
       tt_ha_pr2c_ha_sk1c       TYPE HASHED TABLE OF s_demo WITH UNIQUE KEY comp1 comp2 WITH UNIQUE HASHED KEY sk COMPONENTS comp3,
       tt_so_pr1c_ha_sk2c_alias TYPE SORTED TABLE OF s_demo WITH UNIQUE KEY comp1 WITH UNIQUE HASHED KEY secondary_key ALIAS sec_key COMPONENTS comp2 comp3,
       tt_std_pr1c_so_sk2c      TYPE STANDARD TABLE OF s_demo WITH NON-UNIQUE KEY comp1 WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp2 comp3.

DATA(it_so_pr1c_so_sk2c) = VALUE tt_so_pr1c_so_sk2c( ( comp1 = 1 comp2 = 2 comp3 = 3 comp4 = 'aaa' )
                                                     ( comp1 = 4 comp2 = 5 comp3 = 6 comp4 = 'bbb' )
                                                     ( comp1 = 7 comp2 = 8 comp3 = 9 comp4 = 'ccc' ) ).

DATA it_so_pr2c_so_sk1c TYPE tt_so_pr2c_so_sk1c.
it_so_pr2c_so_sk1c = it_so_pr1c_so_sk2c.
DATA it_ha_pr1c_so_sk2c TYPE tt_ha_pr1c_so_sk2c.
it_ha_pr1c_so_sk2c = it_so_pr1c_so_sk2c.
DATA it_ha_pr2c_ha_sk1c TYPE tt_ha_pr2c_ha_sk1c.
it_ha_pr2c_ha_sk1c = it_so_pr1c_so_sk2c.
DATA it_so_pr1c_ha_sk2c_alias TYPE tt_so_pr1c_ha_sk2c_alias.
it_so_pr1c_ha_sk2c_alias = it_so_pr1c_so_sk2c.
DATA it_std_pr1c_so_sk2c TYPE tt_std_pr1c_so_sk2c.
it_std_pr1c_so_sk2c = it_so_pr1c_so_sk2c.

DATA line TYPE s_demo.

*&---------------------------------------------------------------------*
*& Reading table line by index, using the primary table index
*&---------------------------------------------------------------------*

"Just specifying the index number means referring to the primary table index by default.
"In this case, the internal table must be an index table.

"In the example, the entire table line is assigned to a variable.
"The following examples cover sorted tables (= index tables).
line = it_so_pr1c_so_sk2c[ 1 ].
line = it_so_pr2c_so_sk1c[ 2 ].

"Using such a specification with a hashed table is not possible, as hashed tables do not
"have a primary table index.
"line = it_ha_pr1c_so_sk2c[ 3 ].

*&---------------------------------------------------------------------*
*& Reading table line by index, explicitly specifiying the table index
*&
*& KEY ... INDEX ... addition
*&---------------------------------------------------------------------*

"Using the KEY ... INDEX ... addition, you can specify the:
"- primary table index explicitly (note: the primary table index is the default index)
"- secondary table index by specifying the name of the secondary table key.

"Using the primary table index explicitly
"The following example has the same effect ...
line = it_so_pr1c_so_sk2c[ KEY primary_key INDEX 1 ].
"... as this example, which uses the default primary table index.
line = it_so_pr1c_so_sk2c[ 1 ].

"Using a secondary table index explicitly
line = it_so_pr1c_so_sk2c[ KEY sk INDEX 1 ].

"If sorted secondary table keys are specified for hashed tables, index access is possible
"for hashed tables via the secondary table index.
line = it_ha_pr1c_so_sk2c[ KEY sk INDEX 1 ].

"No index access is possible for hashed secondary table keys, as there is no index.
"line = it_ha_pr2c_ha_sk1c[ KEY sk INDEX 1 ].
``` 

</td>
</tr>


<tr>
<td> Reading table lines by table key </td>
<td>

- `TABLE KEY` addition
  - Requires the table key to be fully specified, i.e. all components of the key (primary table key or secondary table key) must be specified, and no other components can be specified.
  - Works like the `WITH TABLE KEY` addition in `READ TABLE` statements. However, in table expressions, the `COMPONENTS` addition is optional and the key name must be specified.
  - Usually, specifying the primary table key explicitly (using predefined name `primary_key` or an alias, if available) is not required. You can instead also just specify a free key search (i.e. not using any `TABLE KEY`/`KEY` addition) and specify all primary table key components. Then, an optimized search is also performed for sorted and hashed tables. 
- `KEY` addition without `TABLE`:
  - This syntax option reads a line in accordance with a specified free key. 
  - It is not mandatory to specify all components of a sorted table key (the initial left part at least is required). The search is then partly optimized (unlike fully optimized when all key components are specified).
  - Example purposes of such a specification: Determining the existence of a line, or determining a line number for the starting point for a loop starting at that position.
  - Additionally, in case of sorted and secondary table keys, other components not being part of the key can be specified.
  - Same as above, specifying the addition `COMPONENTS` is optional.
  - Just using `KEY` and specifying all key components following the key name works like specifying `TABLE KEY`. The `TABLE KEY` addition just ensures that indeed all key components are specified. 
- Not using any `TABLE KEY`/`KEY` additions:
  - In case of sorted and hashed tables and without using any `TABLE KEY`/`KEY` additions, an optimized search is performed when some or all components of the primary table key are specified as free keys.
- Notes:
  - Binary searches cannot be enforced with table expressions (unlike `READ TABLE` statements).
  - Key names can also be specified dynamically using parentheses `(...)`.

<br>

``` abap
*&---------------------------------------------------------------------*
*& Reading table line by table keys
*&---------------------------------------------------------------------*

*&---------------------------------------------------------------------*
*& TABLE KEY addition
*&---------------------------------------------------------------------*

"Using the TABLE KEY addition, the full table key, i.e. all components of the key (primary table key or
"secondary table key) must be specified.
"No other components can be specified.

"Explicitly specifying the full primary table key
line = it_so_pr1c_so_sk2c[ TABLE KEY primary_key comp1 = 1 ].
"Optional COMPONENTS addition
line = it_ha_pr2c_ha_sk1c[ TABLE KEY primary_key COMPONENTS comp1 = 1 comp2 = 2 ].

"Explicitly specifying the full secondary table key
line = it_so_pr1c_so_sk2c[ TABLE KEY sk comp2 = 2 comp3 = 3 ].
line = it_ha_pr2c_ha_sk1c[ TABLE KEY sk COMPONENTS comp3 = 3 ].
line = it_so_pr1c_ha_sk2c_alias[ TABLE KEY secondary_key COMPONENTS comp2 = 2 comp3 = 3 ].
"Specifying the alias name
line = it_so_pr1c_ha_sk2c_alias[ TABLE KEY sec_key COMPONENTS comp2 = 2 comp3 = 3 ].

"No other components can be specified with TABLE KEY. So, the following statement is not possible.
"line = it_so_pr1c_so_sk2c[ TABLE KEY primary_key comp1 = 1 comp2 = 2 ].
"line = it_so_pr1c_ha_sk2c_alias[ TABLE KEY sec_key COMPONENTS comp2 = 2 comp3 = 3 comp4 = 'aaa' ].

*&---------------------------------------------------------------------*
*& KEY addition
*&---------------------------------------------------------------------*

"Using KEY and specifying all key components (without any other components) work like specifying TABLE KEY
"Primary table key
line = it_so_pr1c_so_sk2c[ KEY primary_key comp1 = 1 ].
line = it_ha_pr2c_ha_sk1c[ KEY primary_key COMPONENTS comp1 = 1 comp2 = 2 ].
"Secondary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 comp3 = 3 ].
line = it_ha_pr2c_ha_sk1c[ KEY sk COMPONENTS comp3 = 3 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY secondary_key COMPONENTS comp2 = 2 comp3 = 3 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY sec_key COMPONENTS comp2 = 2 comp3 = 3 ].

"Unlike TABLE KEY, KEY does not enforce all sorted table key components to be specified + additional
"components can be specified forming a free key specification (see below; also possible for hashed table keys and KEY).
"However, it is required that the left initial part of the sorted table key is specified.
"Otherwise, the statement is not possible. Hashed keys must be fully specified, otherwise
"the statement is not possible.

"Primary sorted table key
"Key specification includes the left initial part of the sorted primary table key
line = it_so_pr2c_so_sk1c[ KEY primary_key comp1 = 1 ].

"Key specification includes a part of the sorted primary table key, but not the left initial part;
"statement not possible
"line = it_so_pr2c_so_sk1c[ KEY primary_key comp2 = 2 ].

"Secondary sorted table key
"Key specification includes the left initial part of the sorted secondary primary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 ].
"Not possible, as the left initial part of the sorted secondary table key is not specified
"line = it_so_pr1c_so_sk2c[ KEY sk comp3 = 3 ].

"(See more examples below) Free key specifications that include the KEY addition and the ...
"... full hashed primary table key
line = it_ha_pr2c_ha_sk1c[ KEY primary_key comp1 = 1 comp2 = 2 comp4 = 'aaa' ].
"... full sorted primary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"... left-initial part of the sorted primary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 comp4 = 'aaa' ].
"... full hashed secondary table key
line = it_so_pr1c_ha_sk2c_alias[ KEY secondary_key comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"... full sorted secondary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"... left-initial part of the sorted secondary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 comp4 = 'aaa' ].

"Not possible
"Incomplete hashed secondary table key
"line = it_so_pr1c_ha_sk2c_alias[ KEY secondary_key comp2 = 2 comp4 = 'aaa' ].
"Incomplete, not left-aligned sorted secondary table key
"line = it_so_pr1c_so_sk2c[ KEY sk comp3 = 3 comp4 = 'aaa' ].

*&---------------------------------------------------------------------*
*& No TABLE KEY/KEY additions
*&---------------------------------------------------------------------*

"Component specifications without any TABLE KEY/KEY addition and that overlap with ...
"... some components of the sorted primary table key (optimized search)
line = it_so_pr2c_so_sk1c[ comp1 = 1 ].
"... all components of the sorted primary table key (optimized search)
line = it_so_pr2c_so_sk1c[ comp1 = 1 comp2 = 2 ].
"... with all components of the hashed primary table key (optimized search)
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 comp2 = 2 ].
"... with some components of the hashed primary table key (no optimization)
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 ].
``` 

</td>
</tr>


<tr>
<td> Reading table lines using free keys </td>
<td>

- Free keys can be specified with and without the `KEY` addition. This corresponds to `WITH KEY` specifications in `READ TABLE` statements.
- Without `KEY`:
  - When free key specifications overlap with some or all components of the primary table key, optimized search can be enabled.   
  - Standard tables are searched linearly. Note that binary searches cannot be enforced with table expressions (unlike `READ TABLE` statements).
  - Sorted tables are searched binarily when the search key covers:
    - the left initial part of the primary table key or
    - the full primary table key.
    Otherwise, the search is linear.
  - Hashed tables are searched in an optimized way using the hash algorithm when the search key covers the full primary table key. Otherwise, the search is linear.  
- With `KEY`:
  - When explicitly specifying a table key, optimized search is performed for primary and secondary table keys with the criteria mentioned above. The criteria apply to sorted and hashed primary and secondary table keys.
  - Differences to the `TABLE KEY` addition: `KEY` does not enforce all sorted table key components to be specified, and additional components can be specified forming a free key specification (the latter is also possible for hashed table keys). However, it is required that the left initial part of the sorted table key is specified. Otherwise, the statement is not possible. Hashed keys must be fully specified, otherwise the statement is not possible.  Just using `KEY` and specifying all key components following the key name works like specifying `TABLE KEY`. 

<br>

``` abap
*&---------------------------------------------------------------------*
*& Free key specified with KEY
*&---------------------------------------------------------------------*

"Free key specification includes left initial part of the sorted primary table key
line = it_so_pr2c_so_sk1c[ KEY primary_key comp1 = 1 comp4 = 'aaa' ].

"Free key specification includes part of the sorted primary table key, but not the left initial part;
"statement not possible
"line = it_so_pr2c_so_sk1c[ KEY primary_key comp2 = 2 comp4 = 'aaa' ].

"Free key specification includes the full sorted primary table key
line = it_so_pr2c_so_sk1c[ KEY primary_key comp1 = 1 comp2 = 2 comp4 = 'aaa' ].

"Free key specification includes the full hashed primary table key
"In case of hashed primary table keys, the full key must be specified, otherwise the statement is not possible.
line = it_ha_pr2c_ha_sk1c[ KEY primary_key comp1 = 1 comp2 = 2 comp4 = 'aaa' ].
"Specifying only parts of the hashed primary table key is not possible
"line = it_ha_pr2c_ha_sk1c[ KEY primary_key comp1 = 1 comp4 = 'aaa' ].
"line = it_ha_pr2c_ha_sk1c[ KEY primary_key comp2 = 2 comp4 = 'aaa' ].

"Free key specification includes the left initial part of a sorted secondary table key
"Note: Specifying the COMPONENTS addition is optional (as is true for the previous examples, too).
line = it_ha_pr1c_so_sk2c[ KEY sk COMPONENTS comp2 = 2 comp4 = 'aaa' ].
line = it_ha_pr1c_so_sk2c[ KEY sk comp2 = 2 comp4 = 'aaa' ].

"Free key specification includes the full hashed secondary table key
line = it_ha_pr2c_ha_sk1c[ KEY sk comp3 = 3 comp4 = 'aaa' ].
line = it_so_pr1c_ha_sk2c_alias[ KEY secondary_key comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"Free key specification includes the full hashed secondary table key, specifying the alias name of the secondary table key
line = it_so_pr1c_ha_sk2c_alias[ KEY sec_key comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"Not including the full hashed secondary table key is not possible
"line = it_so_pr1c_ha_sk2c_alias[ KEY sec_key comp2 = 2 comp4 = 'aaa' ].

*&---------------------------------------------------------------------*
*& Free key specified without KEY
*&---------------------------------------------------------------------*

"Free key specifications do not include any components of the primary or secondary table key
"Therefore, the search is not optimized.
line = it_so_pr1c_so_sk2c[ comp4 = 'ccc' ].
line = it_so_pr2c_so_sk1c[ comp4 = 'ccc' ].

"Free key specifications overlapping with some or all of the primary table key, enabling an optimized search.
"Note the general rule regarding search optimization and (implicitly) referencing the primary table key:
"- Standard tables are searched linearly.
"- Sorted tables are searched binarily when the search key covers:
"  - the left initial part of the primary table key or
"  - the full primary table key.
"  Otherwise, the search is linear.
"- Hashed tables are searched in an optimized way using the hash algorithm when the search key covers
"  the full primary table key. Otherwise, the search is linear.

"Overlap with some components of the sorted primary table key (optimized search)
line = it_so_pr2c_so_sk1c[ comp1 = 1 comp4 = 'aaa' ].
line = it_so_pr2c_so_sk1c[ comp1 = 1 ].
"Overlap with all components of the sorted primary table key (optimized search)
line = it_so_pr2c_so_sk1c[ comp1 = 1 comp2 = 2 ].
line = it_so_pr2c_so_sk1c[ comp1 = 1 comp2 = 2 comp4 = 'aaa' ].
"Overlap with all components of the hashed primary table key (optimized search)
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 comp2 = 2 ].
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 comp2 = 2 comp4 = 'aaa' ].
"Overlap with some components of the hashed primary table key (no optimization)
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 ].
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 comp4 = 'aaa' ].

"Note that syntax warnings can occur
"The following examples show free key specifications that include secondary table key components, but without
"the KEY addition.
"In such cases, the search is not optimized. You may optimize it by specifying the key, or suppress the
"warning using a pragma.

"Overlap with some components of the sorted secondary table key (no optimization)
line = it_ha_pr1c_so_sk2c[ comp2 = 2 ].
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp4 = 'aaa' ].
"Overlap with all components of the sorted secondary table key (no optimization)
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp3 = 3 ].
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"In case of hashed secondary table keys, a warning is issued if the key is fully specified. If only
"a part of the key is specified, no warning is issued.
"Overlap with all components of the hashed secondary table key (no optimization)
line = it_so_pr1c_ha_sk2c_alias[ comp2 = 2 comp3 = 3 ].
line = it_so_pr1c_ha_sk2c_alias[ comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"Overlap with some components of the hashed secondary table key (no optimization, no warning)
line = it_so_pr1c_ha_sk2c_alias[ comp2 = 2 ].
line = it_so_pr1c_ha_sk2c_alias[ comp3 = 3 ].

"Suppressing the warning using a pragma
line = it_ha_pr1c_so_sk2c[ comp2 = 2 ] ##PRIMKEY[SK].
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp4 = 'aaa' ] ##PRIMKEY[SK].
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp3 = 3 ] ##PRIMKEY[SK].
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp3 = 3 comp4 = 'aaa' ] ##PRIMKEY[SK].
line = it_so_pr1c_ha_sk2c_alias[ comp2 = 2 comp3 = 3 ] ##PRIMKEY[SECONDARY_KEY].
line = it_so_pr1c_ha_sk2c_alias[ comp2 = 2 comp3 = 3 comp4 = 'aaa' ] ##PRIMKEY[SECONDARY_KEY].

"In the following example, a component of the secondary table key is specified, but it is
"not the left initial part of the secondary table key. A warning is not issued.
line = it_so_pr1c_so_sk2c[ comp3 = 3 comp4 = 'aaa' ].

*&---------------------------------------------------------------------*
*& Differences to the TABLE KEY addition
*&---------------------------------------------------------------------*

"Key components of the primary table key are fully specified
line = it_so_pr1c_so_sk2c[ TABLE KEY primary_key comp1 = 1 ].
"Including the optional COMPONENTS addition
line = it_so_pr2c_so_sk1c[ TABLE KEY primary_key COMPONENTS comp1 = 1 comp2 = 2 ].
"Key components of the secondary table key are fully specified
line = it_so_pr1c_so_sk2c[ TABLE KEY sk comp2 = 2 comp3 = 3 ].
line = it_so_pr2c_so_sk1c[ TABLE KEY sk COMPONENTS comp3 = 3 ].

"The following examples are not possible, as the key components of the primary table key are not fully specified and/or a free
"key component is specified.
"Left-initial part of the primary table key is specified, but not fully specified
"line = it_so_pr2c_so_sk1c[ TABLE KEY primary_key COMPONENTS comp1 = 1 ].
"Left-initial part of the secondary table key is specified, but not fully specified
"line = it_ha_pr2c_ha_sk1c[ TABLE KEY sk COMPONENTS comp2 = 2 ].
"Part of the secondary table key is specified, but not fully specified (without optional COMPONENTS addition)
"line = it_ha_pr2c_ha_sk1c[ TABLE KEY sk comp3 = 3 ].
"Fully specified primary table key is specified, but also a free key component is specified
"line = it_so_pr2c_so_sk1c[ TABLE KEY primary_key COMPONENTS comp1 = 1 comp2 = 2 comp4 = 'aaa' ].
"Fully specified secondary table key is specified, but also a free key component is specified (without optional COMPONENTS addition)
"line = it_ha_pr2c_ha_sk1c[ TABLE KEY sk COMPONENTS comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
``` 

</td>
</tr>


<tr>
<td> Table expressions in read positions </td>
<td>

This is to emphasize that table expressions can be used in various read positions. The snippet shows a few examples where the read result (i.e. the entire table line content) is considered. Check the notes in the ABAP Keyword Documentation topics about the use. 

<br>

``` abap
*&---------------------------------------------------------------------*
*& Table expressions in read positions
*&---------------------------------------------------------------------*

"Table expression in a read position. Here, it is on the right side of an assignment statement.
DATA(first_line) = it_so_pr1c_so_sk2c[ 1 ].

"Using table expressions as arguments of built-in functions
IF line_exists( it_so_pr1c_so_sk2c[ 5 ] ).
  ... "line found
ELSE.
  ... "line not found
ENDIF.

ASSERT line_index( it_so_pr1c_so_sk2c[ comp4 = 'ccc' ] ) = 3.
``` 

</td>
</tr>


<tr>
<td> Assigning table lines to a field symbol </td>
<td>

``` abap
*&---------------------------------------------------------------------*
*& Assigning table lines to a field symbol
*&---------------------------------------------------------------------*

"Works like READ TABLE ... ASSIGNING ...
ASSIGN it_so_pr1c_so_sk2c[ comp4 = 'bbb' ] TO FIELD-SYMBOL(<line>).
"Note: Table expressions do not set the sy-tabix
"value, except when used with ASSIGN.
ASSERT sy-tabix = 2.
``` 

</td>
</tr>

<tr>
<td> Assigning table lines to a field symbol and setting <code>sy</> components </td>
<td>

- Assigning a non-existent line results in a `sy-subrc` value that is not 0. An exception is not raised. A found line results in value 0 for `sy-subrc`.
- If the assignment fails, `sy-subrc` is set to 4, unless the end of the table is reached during a binary search in sorted tables, in which case `sy-subrc` is set to 8.
- Unlike in other use cases of table expressions, `sy-tabix` is set here. When the line is found, `sy-tabix` is set according to the primary or secondary table index used. In case of hash keys, it is 0. In case of a not found line and `sy-subrc` is 8, and the end of the searched table is reached, `sy-tabix` is set to the number of lines + 1.
- Regarding the assignment, you can also check the [Dynamic Programming](06_Dynamic_Programming.md) cheat sheet regarding dynamic `ASSIGN` statements and the `ELSE UNASSIGN` addition.

<br>

``` abap
*&---------------------------------------------------------------------*
*& Assigning table lines to a field symbol and setting sy components
*&---------------------------------------------------------------------*

"Standard table
ASSIGN it_std_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 1 ] TO FIELD-SYMBOL(<fs1>).
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 1.
ASSERT <fs1> IS ASSIGNED.

"Sorted table
ASSIGN it_so_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 1 ] TO FIELD-SYMBOL(<fs2>).
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 1.
ASSERT <fs2> IS ASSIGNED.

"Hashed table
ASSIGN it_ha_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 1 ] TO FIELD-SYMBOL(<fs3>).
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 0.
ASSERT <fs3> IS ASSIGNED.

"Standard table
ASSIGN it_std_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 100 ] TO FIELD-SYMBOL(<fs4>).
ASSERT sy-subrc = 4.
ASSERT sy-tabix = 0.
ASSERT <fs4> IS NOT ASSIGNED.

"Sorted table
ASSIGN it_so_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 100 ] TO FIELD-SYMBOL(<fs5>).
ASSERT sy-subrc = 8.
ASSERT sy-tabix = 4.
ASSERT <fs5> IS NOT ASSIGNED.

"Hashed table
ASSIGN it_ha_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 100 ] TO FIELD-SYMBOL(<fs6>).
ASSERT sy-subrc = 4.
ASSERT sy-tabix = 0.
ASSERT <fs6> IS NOT ASSIGNED.
``` 

</td>
</tr>


<tr>
<td> Data reference variables pointing to a table line </td>
<td>


``` abap
*&---------------------------------------------------------------------*
*& Data reference variables pointing to a table line
*&---------------------------------------------------------------------*

DATA dref1 TYPE REF TO data.
dref1 = NEW s_demo(  ).
dref1->* = it_std_pr1c_so_sk2c[ 1 ].

DATA(dref2) = NEW s_demo( it_std_pr1c_so_sk2c[ 1 ] ).

"Specifying table expressions as operands in constructor expressions with VALUE and REF
line = VALUE #( it_std_pr1c_so_sk2c[ 1 ] ).
"Works like READ TABLE ... REFERENCE INTO ...
DATA(dref3) = REF #( it_std_pr1c_so_sk2c[ 1 ] ).
``` 

</td>
</tr>

<tr>
<td> Specifying table expressions as operands in constructor expressions with <code>VALUE</code> and <code>REF</code> </td>
<td>


``` abap
*&---------------------------------------------------------------------*
*& Specifying table expressions as operands in constructor expressions
*& VALUE and REF
*&---------------------------------------------------------------------*

line = VALUE #( it_std_pr1c_so_sk2c[ 2 ] ).

"The following example works like READ TABLE ... REFERENCE INTO ...
DATA(line_ref) = REF #( it_std_pr1c_so_sk2c[ 3 ] ).
``` 

</td>
</tr>

<tr>
<td> Specifying a default value for lines that are not found or marking as optional to avoid an exception </td>
<td>

- You can specify default values for lines that are not found to avoid an exception.
- The first example shows catching the execption with a `TRY` control structure.
- The `OPTIONAL` and `DEFAULT` additions can be used in the context of statements using table expressions and constructor expressions (`VALUE` and `REF` are possible). 
- When using `OPTIONAL`, the type-specific initial value is set. After the `DEFAULT` addition, a value is expected that is convertible to the target type. You may also specify another table expression for an alternative table line to be searched.


<br>

``` abap
*&---------------------------------------------------------------------*
*& Specifying a default value for lines that are not found or marking
*& as optional to avoid an exception
*&---------------------------------------------------------------------*

"Accessing a non-existent table line raises a catchable exception
TRY.
    line = it_std_pr1c_so_sk2c[ 4 ].
  CATCH cx_sy_itab_line_not_found INTO DATA(error).
    ...
ENDTRY.
ASSERT error IS NOT INITIAL.

"When using the OPTIONAL addition in the context of VALUE constructor expressions, the exception
"is not raised and the type-specific initial value is assigned to the variable.
line = VALUE #( it_std_pr1c_so_sk2c[ 4 ] OPTIONAL ).

"DEFAULT addition can be used to specify a default value for lines that are not found.
"The default value is assigned to the variable.
line = VALUE #( it_std_pr1c_so_sk2c[ 5 ] DEFAULT it_std_pr1c_so_sk2c[ 1 ] ).
line = VALUE #( it_std_pr1c_so_sk2c[ 6 ] DEFAULT VALUE #( comp1 = 123 ) ).
line = VALUE #( it_std_pr1c_so_sk2c[ 7 ] DEFAULT VALUE #( ) ).
``` 

</td>
</tr>

<tr>
<td> Field symbols and dereferenced data references specified before the square brackets </td>
<td>

The previous examples use concrete internal table names specified before the square brackets. Field symbols and dereferenced data references are also possible.


<br>

``` abap
*&---------------------------------------------------------------------*
*& Field symbols and dereferenced data references specified before the
*& square brackets
*&---------------------------------------------------------------------*

ASSIGN it_std_pr1c_so_sk2c TO FIELD-SYMBOL(<tab>).
line = <tab>[ 1 ].

DATA dref_tab TYPE REF TO tt_std_pr1c_so_sk2c.
dref_tab = NEW #(  ).

dref_tab->* = it_std_pr1c_so_sk2c.
line = dref_tab->*[ 2 ].
``` 

</td>
</tr>

<tr>
<td> Reading multiple lines </td>
<td>

Using table expressions, you can read entire lines individually. This is just to emphasize that when reading multiple lines sequentially, `LOOP` statements and `FOR` loops are recommended.

<br>

``` abap
*&---------------------------------------------------------------------*
*& Reading multiple lines
*&---------------------------------------------------------------------*

"Instead of something like this ...
DO.
  ASSIGN it_std_pr1c_so_sk2c[ sy-index ] TO FIELD-SYMBOL(<fs>).
  IF sy-subrc = 0.
    ...
    "<fs>-comp1 = ...
  ELSE.
    EXIT.
  ENDIF.
ENDDO.

"... a LOOP statement, for example.
LOOP AT it_std_pr1c_so_sk2c ASSIGNING FIELD-SYMBOL(<l>).
  ...
  "<fs>-comp1 = ...
ENDLOOP.
``` 

</td>
</tr>

<tr>
<td> Reading individual components of table lines </td>
<td>


``` abap
*&---------------------------------------------------------------------*
*& Reading individual components of table lines
*&---------------------------------------------------------------------*

"Read component via line read using ...
"... index
DATA(compa) = it_std_pr1c_so_sk2c[ 1 ]-comp1.
"... table key
DATA(compb) = it_std_pr1c_so_sk2c[ TABLE KEY primary_key comp1 = 1 ]-comp2.
DATA(compc) = it_std_pr1c_so_sk2c[ TABLE KEY sk comp2 = 2 comp3 = 3 ]-comp1.
DATA(compd) = it_std_pr1c_so_sk2c[ KEY sk comp2 = 2 comp3 = 3 ]-comp1.
"... free key
DATA(compe) = it_std_pr1c_so_sk2c[ KEY sk comp2 = 2 comp4 = 'aaa' ]-comp1.
DATA(compf) = it_std_pr1c_so_sk2c[ comp4 = 'ccc' ]-comp1.
``` 

</td>
</tr>

<tr>
<td> Chaining table expressions in the context of nested internal tables </td>
<td>

- Table expressions can be chained if the table expression result is a table itself.
- Note the pitfall remarks further down.

<br>

``` abap
*&---------------------------------------------------------------------*
*& Chaining table expressions in the context of nested internal tables
*&---------------------------------------------------------------------*

"Creating a deep internal table
TYPES: BEGIN OF s_sub,
         comp1 TYPE i,
         comp2 TYPE i,
       END OF s_sub,
       tab_type_sub TYPE TABLE OF s_sub WITH EMPTY KEY,
       BEGIN OF s,
         compa TYPE i,
         compb TYPE TABLE OF tab_type_sub WITH EMPTY KEY,
       END OF s,
       tab_type TYPE TABLE OF s WITH EMPTY KEY.

"Expressions helpful when populating
DATA(deep_tab) = VALUE tab_type( ( compa = 1
                                   compb = VALUE #( ( VALUE #( ( comp1 = 3 comp2 = 4 ) ( comp1 = 5 comp2 = 6 ) ) )
                                                    ( VALUE #( ( comp1 = 7 comp2 = 8 ) ( comp1 = 9 comp2 = 10 ) ) ) ) )
                                 ( compa = 2
                                   compb = VALUE #( ( VALUE #( ( comp1 = 11 comp2 = 12 ) ( comp1 = 13 comp2 = 14 ) ) )
                                                    ( VALUE #( ( comp1 = 15 comp2 = 16 ) ( comp1 = 17 comp2 = 18 ) ) ) ) ) ).


"A statement with chained table expressions ...
DATA(num1) = deep_tab[ 2 ]-compb[ 1 ][ 2 ]-comp2.
ASSERT num1 = 14.

"... instead of, for example, multiple statements as follows.
READ TABLE deep_tab INTO DATA(wa1) INDEX 2.
READ TABLE wa1-compb INTO DATA(wa2) INDEX 1.
READ TABLE wa2 INTO DATA(wa3) INDEX 2.
DATA(num2) = wa3-comp2.

ASSERT num2 = num1.
``` 

</td>
</tr>

<tr>
<td> Table expression result having a reference type enabling chainings with the object component selector </td>
<td>


``` abap
*&---------------------------------------------------------------------*
*& Table expression result having a reference type enabling chainings
*& with the object component selector
*&---------------------------------------------------------------------*

DATA itab_ref TYPE TABLE OF REF TO s_demo WITH EMPTY KEY.
itab_ref = VALUE #( ( NEW s_demo( comp1 = 1 comp2 = 30 comp3 = 31 comp4 = 'aaa' ) ) ).

"Reading entire line by dereferencing
DATA(dref_line) = itab_ref[ 1 ]->*.
"Reading component by dereferencing
DATA(dref_compa) = itab_ref[ 1 ]->comp3.
"The following syntax is also possible (dereferencing operator followed
"by the component selector).
DATA(dref_compb) = itab_ref[ 1 ]->*-comp4.
``` 

</td>
</tr>

<tr>
<td> Table expressions in write positions: Writes on the entire line </td>
<td>

Note that you cannot perform writes on entire lines in the context of key tables as key values cannot be changed.

<br>

``` abap
*&---------------------------------------------------------------------*
*& Table expressions in write positions: Writes on the entire line
*&---------------------------------------------------------------------*

"The demo tables are key tables. Therefore, writes on entire lines produce runtime errors.
"it_so_pr1c_so_sk2c[ 3 ] = VALUE #( ).
"it_ha_pr1c_so_sk2c[ comp4 = 'aaa' ] = VALUE #( ).

"In case of standard tables, writes on entire lines are allowed.
it_std_pr1c_so_sk2c[ 1 ] = VALUE #( comp1 = 456 comp4 = 'zzz' ).
CLEAR it_std_pr1c_so_sk2c[ 3 ].
``` 

</td>
</tr>

<tr>
<td> Table expressions in write positions: Writes on individual components </td>
<td>


``` abap
*&---------------------------------------------------------------------*
*& Table expressions in write positions: Writes on individual components
*&---------------------------------------------------------------------*

it_so_pr1c_so_sk2c[ 3 ]-comp4 = 'yyy'.
it_std_pr1c_so_sk2c[ 2 ]-comp4 = 'zzz'.
itab_ref[ 1 ]->comp3 = 123.

"No key value change allowed in key tables
"The following statement causes a runtime error.
"it_so_pr1c_so_sk2c[ 1 ]-comp1 = 987.

"Key value change allowed for standard tables.
it_std_pr1c_so_sk2c[ 1 ]-comp1 = 456.
``` 

</td>
</tr>

<tr>
<td> Dynamic key and component name specifications </td>
<td>

For more information about dynamic programming, refer to the [Dynamic Programming](06_Dynamic_Programming.md) cheat sheet.

<br>

``` abap
*&---------------------------------------------------------------------*
*& Dynamic key and component name specifications
*&---------------------------------------------------------------------*

"Dynamic key and component specifications
line = it_so_pr1c_ha_sk2c_alias[ KEY ('PRIMARY_KEY') COMPONENTS comp1 = 1 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY ('PRIMARY_KEY') comp1 = 1 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY ('SECONDARY_KEY') COMPONENTS comp2 = 2 comp3 = 3 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY ('SEC_KEY') comp2 = 2 comp3 = 3 ].

line = it_so_pr1c_ha_sk2c_alias[ KEY ('PRIMARY_KEY') ('COMP1') = 1 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY ('SEC_KEY') ('COMP2') = 2 ('COMP3') = 3 ].

"Note: Illegal key names trigger a runtime error
"line = it_so_pr1c_ha_sk2c_alias[ KEY ('ABC') ('COMP2') = 2 ('COMP3') = 3 ].
"Illegal component names
"line = it_so_pr1c_ha_sk2c_alias[ KEY ('SEC_KEY') ('COMPX') = 2 ('COMPY') = 3 ].

DATA(key_name) = 'PRIMARY_KEY'.
DATA(comp_name) = 'COMP1'.
line = it_so_pr1c_ha_sk2c_alias[ KEY (key_name) (comp_name) = 1 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY primary_key (comp_name) = 1 ].
``` 

</td>
</tr>


<tr>
<td> Pitfalls regarding table expressions </td>
<td>

- The following example emphasizes that table expressions - expression enabling in modern ABAP as such - comes in very handy. 
- However, also take the maintainability, debuggability and readbility of your code into consideration. 
- The example includes the table expression chaining example from above (that may be fairly hard to understand) and a nonsensical, bad example overusing table expressions (affecting performance).
- Expand the following collapsible section for example code. To try it out, create a demo class named `zcl_demo_abap`. If it already exists, reuse it. Otherwise, create a new class with a different name. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. The example is set up to display output in the console.

<details>
  <summary>🟢 Click to expand for example code</summary>
  <!-- -->

``` abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.



CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.

    "-------------- Chaining table expressions -------------

    "Creating a deep internal table
    TYPES: BEGIN OF s_sub,
             comp1 TYPE i,
             comp2 TYPE i,
           END OF s_sub,
           tab_type_sub TYPE TABLE OF s_sub WITH EMPTY KEY,
           BEGIN OF s,
             compa TYPE i,
             compb TYPE TABLE OF tab_type_sub WITH EMPTY KEY,
           END OF s,
           tab_type TYPE TABLE OF s WITH EMPTY KEY.

    "Expressions helpful when populating
    DATA(deep_tab) = VALUE tab_type( ( compa = 1
                                       compb = VALUE #( ( VALUE #( ( comp1 = 3 comp2 = 4 ) ( comp1 = 5 comp2 = 6 ) ) )
                                                        ( VALUE #( ( comp1 = 7 comp2 = 8 ) ( comp1 = 9 comp2 = 10 ) ) ) ) )
                                     ( compa = 2
                                       compb = VALUE #( ( VALUE #( ( comp1 = 11 comp2 = 12 ) ( comp1 = 13 comp2 = 14 ) ) )
                                                        ( VALUE #( ( comp1 = 15 comp2 = 16 ) ( comp1 = 17 comp2 = 18 ) ) ) ) ) ).

    "Chained table expressions in the context of reading a value from a
    "nested internal table
    "Such a chaining works if the table expression result is a table itself.
    "Such statements are fairly short, using few lines of code, however,
    "they may be hard to understand and debug.
    DATA(num1) = deep_tab[ 2 ]-compb[ 1 ][ 2 ]-comp2.

    out->write( num1 ).

    "A statement as above instead of multiple statements, for example, as follows.
    READ TABLE deep_tab INDEX 2 INTO DATA(wa1).
    READ TABLE wa1-compb INDEX 1 INTO DATA(wa2).
    READ TABLE wa2 INTO DATA(wa3) INDEX 2.
    DATA(num2) = wa3-comp2.

    out->write( num2 ).

    "-------------- Overusing table expression -------------
    "The following examples performs many reads and writes
    "using table expressions. The first example includes multiple
    "table expressions, while the second one is differently designed,
    "without many table expressions. The runtimes of the loops are
    "stored, demonstrating that the second example has a significantly
    "reduced runtime compared to the first example.

    CONSTANTS: num_of_repetitions     TYPE i VALUE 10,
               num_of_assignment_runs TYPE i VALUE 1000.

    TYPES: BEGIN OF struct,
             a TYPE i,
             b TYPE i,
             c TYPE i,
             d TYPE i,
             e TYPE i,
             f TYPE i,
           END OF struct.

    DATA it TYPE TABLE OF struct WITH EMPTY KEY.

    it = VALUE #( ( a = 0 b = 0 c = 0 d = 0 e = 0 f = 0 )
                  ( a = 1 b = 1 c = 1 d = 1 e = 1 f = 1 ) ).
    DATA(it_original) = it.

    DATA runtime_tab TYPE TABLE OF decfloat34 WITH EMPTY KEY.

    DO num_of_repetitions TIMES.
      DATA(ts1) = utclong_current( ).
      DO num_of_assignment_runs TIMES.
        it[ 1 ]-a = sy-index.
        it[ 1 ]-b = sy-index.
        it[ 1 ]-c = sy-index.
        it[ 2 ]-d = sy-index.
        it[ 2 ]-e = sy-index.
        it[ 2 ]-f = sy-index.
        it[ 1 ]-d = it[ 2 ]-d.
        it[ 1 ]-e = it[ 2 ]-e.
        it[ 1 ]-f = it[ 2 ]-f.
        INSERT it[ 1 ] INTO TABLE it.
        INSERT it[ 2 ] INTO TABLE it.
      ENDDO.
      DATA(ts2) = utclong_current( ).
      cl_abap_utclong=>diff( EXPORTING high    = ts2
                                       low     = ts1
                             IMPORTING seconds = DATA(seconds) ).

      APPEND seconds TO runtime_tab.
    ENDDO.

    SORT runtime_tab BY table_line ASCENDING.

    out->write( `Multiple table expressions, fastest run:` ).
    out->write( runtime_tab[ 1 ] ).

    CLEAR runtime_tab.
    it = it_original.

    DO num_of_repetitions TIMES.
      ts1 = utclong_current( ).
      DO num_of_assignment_runs TIMES.
        ASSIGN it[ 1 ] TO FIELD-SYMBOL(<fs1>).
        ASSIGN it[ 2 ] TO FIELD-SYMBOL(<fs2>).
        <fs1>-a = sy-index.
        <fs1>-b = sy-index.
        <fs1>-c = sy-index.
        <fs2>-d = sy-index.
        <fs2>-e = sy-index.
        <fs2>-f = sy-index.
        <fs1>-d = <fs2>-d.
        <fs1>-e = <fs2>-e.
        <fs1>-f = <fs2>-f.
        INSERT <fs1> INTO TABLE it.
        INSERT <fs2> INTO TABLE it.
      ENDDO.
      ts2 = utclong_current( ).
      cl_abap_utclong=>diff( EXPORTING high    = ts2
                                       low     = ts1
                             IMPORTING seconds = seconds ).

      APPEND seconds TO runtime_tab.
    ENDDO.

    SORT runtime_tab BY table_line ASCENDING.

    out->write( `Avoiding overusing table expressions, fastest run:` ).
    out->write( runtime_tab[ 1 ] ).
  ENDMETHOD.
ENDCLASS.
``` 


</details>  

</td>
</tr>
<tr>


</table>


<details>
  <summary>🟢 Click to expand for the table expression demo code snippets</summary>
  <!-- -->

``` abap
TYPES: BEGIN OF s_demo,
         comp1 TYPE i,
         comp2 TYPE i,
         comp3 TYPE i,
         comp4 TYPE c LENGTH 3,
       END OF s_demo,
       "Naming 'logic': pr1c = primary key with 1 component, sk2c = secondary key with 2 components
       tt_so_pr1c_so_sk2c       TYPE SORTED TABLE OF s_demo WITH UNIQUE KEY comp1 WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp2 comp3,
       tt_so_pr2c_so_sk1c       TYPE SORTED TABLE OF s_demo WITH UNIQUE KEY comp1 comp2 WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp3,
       tt_ha_pr1c_so_sk2c       TYPE HASHED TABLE OF s_demo WITH UNIQUE KEY comp1 WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp2 comp3,
       tt_ha_pr2c_ha_sk1c       TYPE HASHED TABLE OF s_demo WITH UNIQUE KEY comp1 comp2 WITH UNIQUE HASHED KEY sk COMPONENTS comp3,
       tt_so_pr1c_ha_sk2c_alias TYPE SORTED TABLE OF s_demo WITH UNIQUE KEY comp1 WITH UNIQUE HASHED KEY secondary_key ALIAS sec_key COMPONENTS comp2 comp3,
       tt_std_pr1c_so_sk2c      TYPE STANDARD TABLE OF s_demo WITH NON-UNIQUE KEY comp1 WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp2 comp3.

DATA(it_so_pr1c_so_sk2c) = VALUE tt_so_pr1c_so_sk2c( ( comp1 = 1 comp2 = 2 comp3 = 3 comp4 = 'aaa' )
                                                     ( comp1 = 4 comp2 = 5 comp3 = 6 comp4 = 'bbb' )
                                                     ( comp1 = 7 comp2 = 8 comp3 = 9 comp4 = 'ccc' ) ).

DATA it_so_pr2c_so_sk1c TYPE tt_so_pr2c_so_sk1c.
it_so_pr2c_so_sk1c = it_so_pr1c_so_sk2c.
DATA it_ha_pr1c_so_sk2c TYPE tt_ha_pr1c_so_sk2c.
it_ha_pr1c_so_sk2c = it_so_pr1c_so_sk2c.
DATA it_ha_pr2c_ha_sk1c TYPE tt_ha_pr2c_ha_sk1c.
it_ha_pr2c_ha_sk1c = it_so_pr1c_so_sk2c.
DATA it_so_pr1c_ha_sk2c_alias TYPE tt_so_pr1c_ha_sk2c_alias.
it_so_pr1c_ha_sk2c_alias = it_so_pr1c_so_sk2c.
DATA it_std_pr1c_so_sk2c TYPE tt_std_pr1c_so_sk2c.
it_std_pr1c_so_sk2c = it_so_pr1c_so_sk2c.

DATA line TYPE s_demo.

*&---------------------------------------------------------------------*
*& Reading table line by index, using the primary table index
*&---------------------------------------------------------------------*

"Just specifying the index number means referring to the primary table index by default.
"In this case, the internal table must be an index table.

"In the example, the entire table line is assigned to a variable.
"The following examples cover sorted tables (= index tables).
line = it_so_pr1c_so_sk2c[ 1 ].
line = it_so_pr2c_so_sk1c[ 2 ].

"Using such a specification with a hashed table is not possible, as hashed tables do not
"have a primary table index.
"line = it_ha_pr1c_so_sk2c[ 3 ].

*&---------------------------------------------------------------------*
*& Reading table line by index, explicitly specifiying the table index
*&
*& KEY ... INDEX ... addition
*&---------------------------------------------------------------------*

"Using the KEY ... INDEX ... addition, you can specify the:
"- primary table index explicitly (note: the primary table index is the default index)
"- secondary table index by specifying the name of the secondary table key.

"Using the primary table index explicitly
"The following example has the same effect ...
line = it_so_pr1c_so_sk2c[ KEY primary_key INDEX 1 ].
"... as this example, which uses the default primary table index.
line = it_so_pr1c_so_sk2c[ 1 ].

"Using a secondary table index explicitly
line = it_so_pr1c_so_sk2c[ KEY sk INDEX 1 ].

"If sorted secondary table keys are specified for hashed tables, index access is possible
"for hashed tables via the secondary table index.
line = it_ha_pr1c_so_sk2c[ KEY sk INDEX 1 ].

"No index access is possible for hashed secondary table keys, as there is no index.
"line = it_ha_pr2c_ha_sk1c[ KEY sk INDEX 1 ].

*&---------------------------------------------------------------------*
*& Reading table line by table keys
*&---------------------------------------------------------------------*

*&---------------------------------------------------------------------*
*& TABLE KEY addition
*&---------------------------------------------------------------------*

"Using the TABLE KEY addition, the full table key, i.e. all components of the key (primary table key or
"secondary table key) must be specified.
"No other components can be specified.

"Explicitly specifying the full primary table key
line = it_so_pr1c_so_sk2c[ TABLE KEY primary_key comp1 = 1 ].
"Optional COMPONENTS addition
line = it_ha_pr2c_ha_sk1c[ TABLE KEY primary_key COMPONENTS comp1 = 1 comp2 = 2 ].

"Explicitly specifying the full secondary table key
line = it_so_pr1c_so_sk2c[ TABLE KEY sk comp2 = 2 comp3 = 3 ].
line = it_ha_pr2c_ha_sk1c[ TABLE KEY sk COMPONENTS comp3 = 3 ].
line = it_so_pr1c_ha_sk2c_alias[ TABLE KEY secondary_key COMPONENTS comp2 = 2 comp3 = 3 ].
"Specifying the alias name
line = it_so_pr1c_ha_sk2c_alias[ TABLE KEY sec_key COMPONENTS comp2 = 2 comp3 = 3 ].

"No other components can be specified with TABLE KEY. So, the following statement is not possible.
"line = it_so_pr1c_so_sk2c[ TABLE KEY primary_key comp1 = 1 comp2 = 2 ].
"line = it_so_pr1c_ha_sk2c_alias[ TABLE KEY sec_key COMPONENTS comp2 = 2 comp3 = 3 comp4 = 'aaa' ].

*&---------------------------------------------------------------------*
*& KEY addition
*&---------------------------------------------------------------------*

"Using KEY and specifying all key components (without any other components) work like specifying TABLE KEY
"Primary table key
line = it_so_pr1c_so_sk2c[ KEY primary_key comp1 = 1 ].
line = it_ha_pr2c_ha_sk1c[ KEY primary_key COMPONENTS comp1 = 1 comp2 = 2 ].
"Secondary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 comp3 = 3 ].
line = it_ha_pr2c_ha_sk1c[ KEY sk COMPONENTS comp3 = 3 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY secondary_key COMPONENTS comp2 = 2 comp3 = 3 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY sec_key COMPONENTS comp2 = 2 comp3 = 3 ].

"Unlike TABLE KEY, KEY does not enforce all sorted table key components to be specified + additional
"components can be specified forming a free key specification (see below; also possible for hashed table keys and KEY).
"However, it is required that the left initial part of the sorted table key is specified.
"Otherwise, the statement is not possible. Hashed keys must be fully specified, otherwise
"the statement is not possible.

"Primary sorted table key
"Key specification includes the left initial part of the sorted primary table key
line = it_so_pr2c_so_sk1c[ KEY primary_key comp1 = 1 ].

"Key specification includes a part of the sorted primary table key, but not the left initial part;
"statement not possible
"line = it_so_pr2c_so_sk1c[ KEY primary_key comp2 = 2 ].

"Secondary sorted table key
"Key specification includes the left initial part of the sorted secondary primary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 ].
"Not possible, as the left initial part of the sorted secondary table key is not specified
"line = it_so_pr1c_so_sk2c[ KEY sk comp3 = 3 ].

"(See more examples below) Free key specifications that include the KEY addition and the ...
"... full hashed primary table key
line = it_ha_pr2c_ha_sk1c[ KEY primary_key comp1 = 1 comp2 = 2 comp4 = 'aaa' ].
"... full sorted primary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"... left-initial part of the sorted primary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 comp4 = 'aaa' ].
"... full hashed secondary table key
line = it_so_pr1c_ha_sk2c_alias[ KEY secondary_key comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"... full sorted secondary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"... left-initial part of the sorted secondary table key
line = it_so_pr1c_so_sk2c[ KEY sk comp2 = 2 comp4 = 'aaa' ].

"Not possible
"Incomplete hashed secondary table key
"line = it_so_pr1c_ha_sk2c_alias[ KEY secondary_key comp2 = 2 comp4 = 'aaa' ].
"Incomplete, not left-aligned sorted secondary table key
"line = it_so_pr1c_so_sk2c[ KEY sk comp3 = 3 comp4 = 'aaa' ].

*&---------------------------------------------------------------------*
*& No TABLE KEY/KEY additions
*&---------------------------------------------------------------------*

"Component specifications without any TABLE KEY/KEY addition and that overlap with ...
"... some components of the sorted primary table key (optimized search)
line = it_so_pr2c_so_sk1c[ comp1 = 1 ].
"... all components of the sorted primary table key (optimized search)
line = it_so_pr2c_so_sk1c[ comp1 = 1 comp2 = 2 ].
"... with all components of the hashed primary table key (optimized search)
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 comp2 = 2 ].
"... with some components of the hashed primary table key (no optimization)
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 ].

*&---------------------------------------------------------------------*
*& Free key specified with KEY
*&---------------------------------------------------------------------*

"Free key specification includes left initial part of the sorted primary table key
line = it_so_pr2c_so_sk1c[ KEY primary_key comp1 = 1 comp4 = 'aaa' ].

"Free key specification includes part of the sorted primary table key, but not the left initial part;
"statement not possible
"line = it_so_pr2c_so_sk1c[ KEY primary_key comp2 = 2 comp4 = 'aaa' ].

"Free key specification includes the full sorted primary table key
line = it_so_pr2c_so_sk1c[ KEY primary_key comp1 = 1 comp2 = 2 comp4 = 'aaa' ].

"Free key specification includes the full hashed primary table key
"In case of hashed primary table keys, the full key must be specified, otherwise the statement is not possible.
line = it_ha_pr2c_ha_sk1c[ KEY primary_key comp1 = 1 comp2 = 2 comp4 = 'aaa' ].
"Specifying only parts of the hashed primary table key is not possible
"line = it_ha_pr2c_ha_sk1c[ KEY primary_key comp1 = 1 comp4 = 'aaa' ].
"line = it_ha_pr2c_ha_sk1c[ KEY primary_key comp2 = 2 comp4 = 'aaa' ].

"Free key specification includes the left initial part of a sorted secondary table key
"Note: Specifying the COMPONENTS addition is optional (as is true for the previous examples, too).
line = it_ha_pr1c_so_sk2c[ KEY sk COMPONENTS comp2 = 2 comp4 = 'aaa' ].
line = it_ha_pr1c_so_sk2c[ KEY sk comp2 = 2 comp4 = 'aaa' ].

"Free key specification includes the full hashed secondary table key
line = it_ha_pr2c_ha_sk1c[ KEY sk comp3 = 3 comp4 = 'aaa' ].
line = it_so_pr1c_ha_sk2c_alias[ KEY secondary_key comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"Free key specification includes the full hashed secondary table key, specifying the alias name of the secondary table key
line = it_so_pr1c_ha_sk2c_alias[ KEY sec_key comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"Not including the full hashed secondary table key is not possible
"line = it_so_pr1c_ha_sk2c_alias[ KEY sec_key comp2 = 2 comp4 = 'aaa' ].

*&---------------------------------------------------------------------*
*& Free key specified without KEY
*&---------------------------------------------------------------------*

"Free key specifications do not include any components of the primary or secondary table key
"Therefore, the search is not optimized.
line = it_so_pr1c_so_sk2c[ comp4 = 'ccc' ].
line = it_so_pr2c_so_sk1c[ comp4 = 'ccc' ].

"Free key specifications overlapping with some or all of the primary table key, enabling an optimized search.
"Note the general rule regarding search optimization and (implicitly) referencing the primary table key:
"- Standard tables are searched linearly.
"- Sorted tables are searched binarily when the search key covers:
"  - the left initial part of the primary table key or
"  - the full primary table key.
"  Otherwise, the search is linear.
"- Hashed tables are searched in an optimized way using the hash algorithm when the search key covers
"  the full primary table key. Otherwise, the search is linear.

"Overlap with some components of the sorted primary table key (optimized search)
line = it_so_pr2c_so_sk1c[ comp1 = 1 comp4 = 'aaa' ].
line = it_so_pr2c_so_sk1c[ comp1 = 1 ].
"Overlap with all components of the sorted primary table key (optimized search)
line = it_so_pr2c_so_sk1c[ comp1 = 1 comp2 = 2 ].
line = it_so_pr2c_so_sk1c[ comp1 = 1 comp2 = 2 comp4 = 'aaa' ].
"Overlap with all components of the hashed primary table key (optimized search)
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 comp2 = 2 ].
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 comp2 = 2 comp4 = 'aaa' ].
"Overlap with some components of the hashed primary table key (no optimization)
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 ].
line = it_ha_pr2c_ha_sk1c[ comp1 = 1 comp4 = 'aaa' ].

"Note that syntax warnings can occur
"The following examples show free key specifications that include secondary table key components, but without
"the KEY addition.
"In such cases, the search is not optimized. You may optimize it by specifying the key, or suppress the
"warning using a pragma.

"Overlap with some components of the sorted secondary table key (no optimization)
line = it_ha_pr1c_so_sk2c[ comp2 = 2 ].
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp4 = 'aaa' ].
"Overlap with all components of the sorted secondary table key (no optimization)
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp3 = 3 ].
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"In case of hashed secondary table keys, a warning is issued if the key is fully specified. If only
"a part of the key is specified, no warning is issued.
"Overlap with all components of the hashed secondary table key (no optimization)
line = it_so_pr1c_ha_sk2c_alias[ comp2 = 2 comp3 = 3 ].
line = it_so_pr1c_ha_sk2c_alias[ comp2 = 2 comp3 = 3 comp4 = 'aaa' ].
"Overlap with some components of the hashed secondary table key (no optimization, no warning)
line = it_so_pr1c_ha_sk2c_alias[ comp2 = 2 ].
line = it_so_pr1c_ha_sk2c_alias[ comp3 = 3 ].

"Suppressing the warning using a pragma
line = it_ha_pr1c_so_sk2c[ comp2 = 2 ] ##PRIMKEY[SK].
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp4 = 'aaa' ] ##PRIMKEY[SK].
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp3 = 3 ] ##PRIMKEY[SK].
line = it_ha_pr1c_so_sk2c[ comp2 = 2 comp3 = 3 comp4 = 'aaa' ] ##PRIMKEY[SK].
line = it_so_pr1c_ha_sk2c_alias[ comp2 = 2 comp3 = 3 ] ##PRIMKEY[SECONDARY_KEY].
line = it_so_pr1c_ha_sk2c_alias[ comp2 = 2 comp3 = 3 comp4 = 'aaa' ] ##PRIMKEY[SECONDARY_KEY].

"In the following example, a component of the secondary table key is specified, but it is
"not the left initial part of the secondary table key. A warning is not issued.
line = it_so_pr1c_so_sk2c[ comp3 = 3 comp4 = 'aaa' ].

*&---------------------------------------------------------------------*
*& Differences to the TABLE KEY addition
*&---------------------------------------------------------------------*

"Key components of the primary table key are fully specified
line = it_so_pr1c_so_sk2c[ TABLE KEY primary_key comp1 = 1 ].
"Including the optional COMPONENTS addition
line = it_so_pr2c_so_sk1c[ TABLE KEY primary_key COMPONENTS comp1 = 1 comp2 = 2 ].
"Key components of the secondary table key are fully specified
line = it_so_pr1c_so_sk2c[ TABLE KEY sk comp2 = 2 comp3 = 3 ].
line = it_so_pr2c_so_sk1c[ TABLE KEY sk COMPONENTS comp3 = 3 ].

"The following examples are not possible, as the key components of the primary table key are not fully specified and/or a free
"key component is specified.
"Left-initial part of the primary table key is specified, but not fully specified
"line = it_so_pr2c_so_sk1c[ TABLE KEY primary_key COMPONENTS comp1 = 1 ].
"Left-initial part of the secondary table key is specified, but not fully specified
"line = it_ha_pr2c_ha_sk1c[ TABLE KEY sk COMPONENTS comp2 = 2 ].
"Part of the secondary table key is specified, but not fully specified (without optional COMPONENTS addition)
"line = it_ha_pr2c_ha_sk1c[ TABLE KEY sk comp3 = 3 ].
"Fully specified primary table key is specified, but also a free key component is specified
"line = it_so_pr2c_so_sk1c[ TABLE KEY primary_key COMPONENTS comp1 = 1 comp2 = 2 comp4 = 'aaa' ].
"Fully specified secondary table key is specified, but also a free key component is specified (without optional COMPONENTS addition)
"line = it_ha_pr2c_ha_sk1c[ TABLE KEY sk COMPONENTS comp2 = 2 comp3 = 3 comp4 = 'aaa' ].

*&---------------------------------------------------------------------*
*& Table expressions in read positions
*&---------------------------------------------------------------------*

"Table expression in a read position. Here, it is on the right side of an assignment statement.
DATA(first_line) = it_so_pr1c_so_sk2c[ 1 ].

"Using table expressions as arguments of built-in functions
IF line_exists( it_so_pr1c_so_sk2c[ 5 ] ).
  ... "line found
ELSE.
  ... "line not found
ENDIF.

ASSERT line_index( it_so_pr1c_so_sk2c[ comp4 = 'ccc' ] ) = 3.

*&---------------------------------------------------------------------*
*& Assigning table lines to a field symbol
*&---------------------------------------------------------------------*

"Works like READ TABLE ... ASSIGNING ...
ASSIGN it_so_pr1c_so_sk2c[ comp4 = 'bbb' ] TO FIELD-SYMBOL(<line>).
"Note: Table expressions do not set the sy-tabix
"value, except when used with ASSIGN.
ASSERT sy-tabix = 2.

*&---------------------------------------------------------------------*
*& Assigning table lines to a field symbol and setting sy components
*&---------------------------------------------------------------------*

"Standard table
ASSIGN it_std_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 1 ] TO FIELD-SYMBOL(<fs1>).
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 1.
ASSERT <fs1> IS ASSIGNED.

"Sorted table
ASSIGN it_so_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 1 ] TO FIELD-SYMBOL(<fs2>).
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 1.
ASSERT <fs2> IS ASSIGNED.

"Hashed table
ASSIGN it_ha_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 1 ] TO FIELD-SYMBOL(<fs3>).
ASSERT sy-subrc = 0.
ASSERT sy-tabix = 0.
ASSERT <fs3> IS ASSIGNED.

"Standard table
ASSIGN it_std_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 100 ] TO FIELD-SYMBOL(<fs4>).
ASSERT sy-subrc = 4.
ASSERT sy-tabix = 0.
ASSERT <fs4> IS NOT ASSIGNED.

"Sorted table
ASSIGN it_so_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 100 ] TO FIELD-SYMBOL(<fs5>).
ASSERT sy-subrc = 8.
ASSERT sy-tabix = 4.
ASSERT <fs5> IS NOT ASSIGNED.

"Hashed table
ASSIGN it_ha_pr1c_so_sk2c[ KEY primary_key COMPONENTS comp1 = 100 ] TO FIELD-SYMBOL(<fs6>).
ASSERT sy-subrc = 4.
ASSERT sy-tabix = 0.
ASSERT <fs6> IS NOT ASSIGNED.

*&---------------------------------------------------------------------*
*& Data reference variables pointing to a table line
*&---------------------------------------------------------------------*

DATA dref1 TYPE REF TO data.
dref1 = NEW s_demo(  ).
dref1->* = it_std_pr1c_so_sk2c[ 1 ].

DATA(dref2) = NEW s_demo( it_std_pr1c_so_sk2c[ 1 ] ).

"Specifying table expressions as operands in constructor expressions with VALUE and REF
line = VALUE #( it_std_pr1c_so_sk2c[ 1 ] ).
"Works like READ TABLE ... REFERENCE INTO ...
DATA(dref3) = REF #( it_std_pr1c_so_sk2c[ 1 ] ).

*&---------------------------------------------------------------------*
*& Specifying table expressions as operands in constructor expressions
*& VALUE and REF
*&---------------------------------------------------------------------*

line = VALUE #( it_std_pr1c_so_sk2c[ 2 ] ).

"The following example works like READ TABLE ... REFERENCE INTO ...
DATA(line_ref) = REF #( it_std_pr1c_so_sk2c[ 3 ] ).

*&---------------------------------------------------------------------*
*& Specifying a default value for lines that are not found or marking
*& as optional to avoid an exception
*&---------------------------------------------------------------------*

"Accessing a non-existent table line raises a catchable exception
TRY.
    line = it_std_pr1c_so_sk2c[ 4 ].
  CATCH cx_sy_itab_line_not_found INTO DATA(error).
    ...
ENDTRY.
ASSERT error IS NOT INITIAL.

"When using the OPTIONAL addition in the context of VALUE constructor expressions, the exception
"is not raised and the type-specific initial value is assigned to the variable.
line = VALUE #( it_std_pr1c_so_sk2c[ 4 ] OPTIONAL ).

"DEFAULT addition can be used to specify a default value for lines that are not found.
"The default value is assigned to the variable.
line = VALUE #( it_std_pr1c_so_sk2c[ 5 ] DEFAULT it_std_pr1c_so_sk2c[ 1 ] ).
line = VALUE #( it_std_pr1c_so_sk2c[ 6 ] DEFAULT VALUE #( comp1 = 123 ) ).
line = VALUE #( it_std_pr1c_so_sk2c[ 7 ] DEFAULT VALUE #( ) ).

*&---------------------------------------------------------------------*
*& Field symbols and dereferenced data references specified before the
*& square brackets
*&---------------------------------------------------------------------*

ASSIGN it_std_pr1c_so_sk2c TO FIELD-SYMBOL(<tab>).
line = <tab>[ 1 ].

DATA dref_tab TYPE REF TO tt_std_pr1c_so_sk2c.
dref_tab = NEW #(  ).

dref_tab->* = it_std_pr1c_so_sk2c.
line = dref_tab->*[ 2 ].

*&---------------------------------------------------------------------*
*& Reading multiple lines
*&---------------------------------------------------------------------*

"Instead of something like this ...
DO.
  ASSIGN it_std_pr1c_so_sk2c[ sy-index ] TO FIELD-SYMBOL(<fs>).
  IF sy-subrc = 0.
    ...
    "<fs>-comp1 = ...
  ELSE.
    EXIT.
  ENDIF.
ENDDO.

"... a LOOP statement, for example.
LOOP AT it_std_pr1c_so_sk2c ASSIGNING FIELD-SYMBOL(<l>).
  ...
  "<fs>-comp1 = ...
ENDLOOP.

*&---------------------------------------------------------------------*
*& Reading individual components of table lines
*&---------------------------------------------------------------------*

"Read component via line read using ...
"... index
DATA(compa) = it_std_pr1c_so_sk2c[ 1 ]-comp1.
"... table key
DATA(compb) = it_std_pr1c_so_sk2c[ TABLE KEY primary_key comp1 = 1 ]-comp2.
DATA(compc) = it_std_pr1c_so_sk2c[ TABLE KEY sk comp2 = 2 comp3 = 3 ]-comp1.
DATA(compd) = it_std_pr1c_so_sk2c[ KEY sk comp2 = 2 comp3 = 3 ]-comp1.
"... free key
DATA(compe) = it_std_pr1c_so_sk2c[ KEY sk comp2 = 2 comp4 = 'aaa' ]-comp1.
DATA(compf) = it_std_pr1c_so_sk2c[ comp4 = 'ccc' ]-comp1.

*&---------------------------------------------------------------------*
*& Chaining table expressions in the context of nested internal tables
*&---------------------------------------------------------------------*

"Creating a deep internal table
TYPES: BEGIN OF s_sub,
         comp1 TYPE i,
         comp2 TYPE i,
       END OF s_sub,
       tab_type_sub TYPE TABLE OF s_sub WITH EMPTY KEY,
       BEGIN OF s,
         compa TYPE i,
         compb TYPE TABLE OF tab_type_sub WITH EMPTY KEY,
       END OF s,
       tab_type TYPE TABLE OF s WITH EMPTY KEY.

"Expressions helpful when populating
DATA(deep_tab) = VALUE tab_type( ( compa = 1
                                   compb = VALUE #( ( VALUE #( ( comp1 = 3 comp2 = 4 ) ( comp1 = 5 comp2 = 6 ) ) )
                                                    ( VALUE #( ( comp1 = 7 comp2 = 8 ) ( comp1 = 9 comp2 = 10 ) ) ) ) )
                                 ( compa = 2
                                   compb = VALUE #( ( VALUE #( ( comp1 = 11 comp2 = 12 ) ( comp1 = 13 comp2 = 14 ) ) )
                                                    ( VALUE #( ( comp1 = 15 comp2 = 16 ) ( comp1 = 17 comp2 = 18 ) ) ) ) ) ).


"A statement with chained table expressions ...
DATA(num1) = deep_tab[ 2 ]-compb[ 1 ][ 2 ]-comp2.
ASSERT num1 = 14.

"... instead of, for example, multiple statements as follows.
READ TABLE deep_tab INTO DATA(wa1) INDEX 2.
READ TABLE wa1-compb INTO DATA(wa2) INDEX 1.
READ TABLE wa2 INTO DATA(wa3) INDEX 2.
DATA(num2) = wa3-comp2.

ASSERT num2 = num1.

*&---------------------------------------------------------------------*
*& Table expression result having a reference type enabling chainings
*& with the object component selector
*&---------------------------------------------------------------------*

DATA itab_ref TYPE TABLE OF REF TO s_demo WITH EMPTY KEY.
itab_ref = VALUE #( ( NEW s_demo( comp1 = 1 comp2 = 30 comp3 = 31 comp4 = 'aaa' ) ) ).

"Reading entire line by dereferencing
DATA(dref_line) = itab_ref[ 1 ]->*.
"Reading component by dereferencing
DATA(dref_compa) = itab_ref[ 1 ]->comp3.
"The following syntax is also possible (dereferencing operator followed
"by the component selector).
DATA(dref_compb) = itab_ref[ 1 ]->*-comp4.

*&---------------------------------------------------------------------*
*& Table expressions in write positions: Writes on the entire line
*&---------------------------------------------------------------------*

"The demo tables are key tables. Therefore, writes on entire lines produce runtime errors.
"it_so_pr1c_so_sk2c[ 3 ] = VALUE #( ).
"it_ha_pr1c_so_sk2c[ comp4 = 'aaa' ] = VALUE #( ).

"In case of standard tables, writes on entire lines are allowed.
it_std_pr1c_so_sk2c[ 1 ] = VALUE #( comp1 = 456 comp4 = 'zzz' ).
CLEAR it_std_pr1c_so_sk2c[ 3 ].

*&---------------------------------------------------------------------*
*& Table expressions in write positions: Writes on individual components
*&---------------------------------------------------------------------*

it_so_pr1c_so_sk2c[ 3 ]-comp4 = 'yyy'.
it_std_pr1c_so_sk2c[ 2 ]-comp4 = 'zzz'.
itab_ref[ 1 ]->comp3 = 123.

"No key value change allowed in key tables
"The following statement causes a runtime error.
"it_so_pr1c_so_sk2c[ 1 ]-comp1 = 987.

"Key value change allowed for standard tables.
it_std_pr1c_so_sk2c[ 1 ]-comp1 = 456.

*&---------------------------------------------------------------------*
*& Dynamic key and component name specifications
*&---------------------------------------------------------------------*

"Dynamic key and component specifications
line = it_so_pr1c_ha_sk2c_alias[ KEY ('PRIMARY_KEY') COMPONENTS comp1 = 1 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY ('PRIMARY_KEY') comp1 = 1 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY ('SECONDARY_KEY') COMPONENTS comp2 = 2 comp3 = 3 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY ('SEC_KEY') comp2 = 2 comp3 = 3 ].

line = it_so_pr1c_ha_sk2c_alias[ KEY ('PRIMARY_KEY') ('COMP1') = 1 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY ('SEC_KEY') ('COMP2') = 2 ('COMP3') = 3 ].

"Note: Illegal key names trigger a runtime error
"line = it_so_pr1c_ha_sk2c_alias[ KEY ('ABC') ('COMP2') = 2 ('COMP3') = 3 ].
"Illegal component names
"line = it_so_pr1c_ha_sk2c_alias[ KEY ('SEC_KEY') ('COMPX') = 2 ('COMPY') = 3 ].

DATA(key_name) = 'PRIMARY_KEY'.
DATA(comp_name) = 'COMP1'.
line = it_so_pr1c_ha_sk2c_alias[ KEY (key_name) (comp_name) = 1 ].
line = it_so_pr1c_ha_sk2c_alias[ KEY primary_key (comp_name) = 1 ].
``` 


</details>  


<p align="right"><a href="#top">⬆️ back to top</a></p>

## Processing Multiple Internal Table Lines Sequentially

If you are interested not only in single table lines, but in the entire
table content or in specific parts of it, you can use [`LOOP
AT`](https://help.sap.com/docs/abap-cloud/abap-keyword/loop-at-itab-basic-form)
statements to process table lines sequentially. As above, you
can use multiple options for target areas: work area, field
symbol, data reference. There are multiple additions to the `LOOP AT`
statements to further restrict the table content to be processed.

Simple form:
``` abap
"The target is an existing work area.
DATA wa LIKE LINE OF it.

LOOP AT it INTO wa. 
  "No addition of the loop statement; all lines are processed
  "Statements in this block are relevant for each individual table line.
  ...
ENDLOOP.

"Work area declared inline
LOOP AT itab INTO DATA(wa_inl).
  ...
ENDLOOP.

"Field symbols
FIELD-SYMBOLS <fs> LIKE LINE OF it.

LOOP AT it ASSIGNING <fs>.
  ...
ENDLOOP.

LOOP AT it ASSIGNING FIELD-SYMBOL(<fs_inl>).
  ...
ENDLOOP.

"Data reference variables
DATA dref TYPE REF TO dbtab.

LOOP AT it REFERENCE INTO dref.
  ...
ENDLOOP.

LOOP AT it REFERENCE INTO DATA(dref_inl).
  ...
ENDLOOP.

"Table key specification (snippet uses example table from above)
"The specified table key affects the order in which the table lines
"are accessed and the evaluation of the other conditions.

LOOP AT it INTO wa USING KEY primary_key.
"LOOP AT it INTO wa USING KEY pk.            "primary key alias
"LOOP AT it INTO wa USING KEY sec_key.       "secondary key
"LOOP AT it INTO wa USING KEY sk.            "secondary key alias
  ...
ENDLOOP.
```

- The order in which tables are iterated depends on the table category. 
  - Note the [`STEP`](https://help.sap.com/docs/abap-cloud/abap-keyword/loop-at-itab-cond) addition, which is also available for other ABAP statements.  
- Index tables are looped over in ascending order by the index. 
- Hashed tables are looped in the order in which the lines were added to the table. You can also sort the table before the loop. 
- During the loop, the system field `sy-tabix` is set to the number of the currently processed table
line. This is not true for hashed tables. There, `sy-tabix` is `0`. 
- Note that if you want to work with the value of `sy-tabix`, you
should do so immediately after the `LOOP` statement (e.g. by storing the value in a helper variable) to avoid possible overwriting in statements contained in the loop block.

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Restricting the Area of a Table to Be Looped Over

The additions of `LOOP` statements come into play when you want to restrict the table content to be respected by the loop because
you do not want to loop over the entire table. Note that the examples only show work areas as target objects to hold the table line read. 
Other options are possible as shown above.

``` abap
"FROM/TO: Only for index tables

"Specifying an index range
LOOP AT it INTO wa FROM 2 TO 5.
  ...
ENDLOOP.

"From specified line until the end
LOOP AT it INTO wa FROM 2.
  ...
ENDLOOP.

"From first line until the specified line
LOOP AT it INTO wa TO 5.
  ...
ENDLOOP.

"WHERE clause: Restricting lines based on logical expression

LOOP AT it INTO wa WHERE a > 1 AND b < 4.
  ...
ENDLOOP.

"No interest in the table content; only relevant system fields are populated

"Mandatory WHERE clause
LOOP AT it TRANSPORTING NO FIELDS WHERE a < 5.
  ...
ENDLOOP.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Defining the Step Size and the Direction of Loop Passes

Find more information in the [`STEP`](https://help.sap.com/docs/abap-cloud/abap-keyword/loop-at-itab-cond) topic and in the section [`STEP` Addition](#step-addition). Note that the addition is also available for other ABAP statements.  

``` abap
"STEP addition for defining the step size and the direction of the loop
"- Step size: Specified by the absolute value of an integer
"- Direction: Specified by a positive (forward loop) or negative 
"  (loop in reverse order) integer 

"Reversing the loop order using a negative integer
"Each line is read indicated by the absolute value 1
LOOP AT it INTO wa STEP -1.
  ...
ENDLOOP.

"Forward loop by specifiying a positive integer
"In the example, every second line is read.
"Note: Omitting STEP means STEP 1 by default.
LOOP AT it INTO wa STEP 2.
  ...
ENDLOOP.

"STEP with other additions
"The example uses the additions FROM and TO.
"Note: If the value after STEP is negative, the value
"after FROM must be greater than the value after TO.
LOOP AT it INTO wa FROM 6 TO 3 STEP -2.
  ...
ENDLOOP.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Iteration Expressions

Iteration expressions with [`FOR`](https://help.sap.com/docs/abap-cloud/abap-keyword/for-iteration-expressions) as part of certain constructor expressions allow you to create content of an internal table by evaluating one or more source tables.

```abap
TYPES ty_int_tab TYPE TABLE OF i WITH EMPTY KEY.
DATA(int_table_a) = VALUE ty_int_tab( ( 1 ) ( 2 ) ( 3 ) ( 4 ) ( 5 ) ).
DATA int_table_b TYPE ty_int_tab.
int_table_b = VALUE #( FOR wa_b IN int_table_a ( wa_b * 2 ) ).
"Table Content: 2 / 4 / 6 / 8 / 10

"Instead of, for example, a LOOP statement as follows:
DATA int_table_c TYPE ty_int_tab.
LOOP AT int_table_a INTO DATA(wa_c).
  INSERT wa_c * 3 INTO TABLE int_table_c.
ENDLOOP.
"Table content: 3 / 6 / 9 / 12 / 15
```

The expressions are covered in the [Constructor Expressions](05_Constructor_Expressions.md) cheat sheet:
- [Iteration Expressions Using FOR](05_Constructor_Expressions.md#iteration-expressions-using-for)
- Special reduction operator `REDUCE` that is based on iteration expressions: [REDUCE](05_Constructor_Expressions.md#reduce)

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Interrupting and Exiting Loops

ABAP keywords such as 
- `CONTINUE` (terminating the current loop pass, continuing with the next)
- `CHECK` (conditional termination termination of the current loop pass if the logical expression is false), and 
- `EXIT` (loop terminated completely), 

are available to exit and interrupt loops. Find more information in the [Program Flow Logic](13_Program_Flow_Logic.md#interrupting-and-exiting-loops) cheat sheet.

In the following example, the loop is exited using the `EXIT` statement when a certain condition is met.
```abap
DATA(str_table) = VALUE string_table( ( `a` ) ( `b` ) ( `c` ) ( `d` ) ( `e` ) ( `f` ) ).
LOOP AT str_table INTO DATA(wa).
  DATA(tabix) = sy-tabix.
  IF wa = `e`.
    EXIT.
  ENDIF.
ENDLOOP.
ASSERT tabix = 5.
```    

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Inserting and Deleting Lines in Internal Tables in Loops

- In a loop, you can change the values of the current table line's components. You can also delete or insert entire lines.
- The position of these new or deleted lines is determined by the table index or a sorted key. For hashed tables or hash keys, the position is determined by the insertion order (though this can be changed with the `SORT` statement).
- After the currently processed table line, ...
  - inserting a line: The new line is processed in the next loop pass (watch out for a non-terminating loop).
  - deleting a line: The deleted line is not processed in the next loop pass.
- Before the currently processed table line, ...
  - inserting a line: The internal loop counter (`sy-tabix`) increases accordingly (in the case of index tables, sorted keys).
  - deleting a line: The internal loop counter (`sy-tabix`) decreases accordingly.
- You cannot replace or clear the entire table body in a loop. If detected statically, a syntax error is displayed.

The following examples explore the insertion and deletion of lines when looping across internal tables: 

```abap
"Creating and populating a demo standard internal table to
"work with in the example loops
TYPES: BEGIN OF s_loop_mod,
            text TYPE string,
            num  TYPE i,
        END OF s_loop_mod,
        t_loop_mod TYPE TABLE OF s_loop_mod WITH EMPTY KEY.

"Inserting 10 entries into the demo table
DATA(itab_original) = VALUE t_loop_mod( FOR x = 1 WHILE x <= 10 ( text = x ) ).
DATA(itab) = itab_original.

*&---------------------------------------------------------------------*
*& Inserting a line after the current line
*&---------------------------------------------------------------------*

"The example inserts a line after the currently processed line
"using an INSERT statement and specifying the index value
"(sy-tabix value + 1). The 'num' component is assigned the
"current sy-tabix value.
"Note: In all statements, the sy-tabix value is stored in a
"variable right after the LOOP statement. Assume that multiple
"statements are included before the statement that actually uses
"the current sy-tabix value. Other statements that potentially
"change the sy-tabix value might interfere.
"An EXIT statement takes care of exiting the loop. In the example,
"all values of the 'num' component in the original table lines
"(except the first line) are initial as the loop is exited.
LOOP AT itab ASSIGNING FIELD-SYMBOL(<fs>).
  DATA(tabix) = sy-tabix.
  <fs>-num = tabix.
  INSERT VALUE #( text = tabix ) INTO itab INDEX tabix + 1.
  IF tabix = 50.
   EXIT.
  ENDIF.
ENDLOOP.

*Internal table content (parts of it):
*TEXT    NUM
*1       1
*1       2
*2       3
*3       4
*4       5
*...
*48      49
*49      50
*50      0
*2       0
*3       0
*4       0
*...

*&---------------------------------------------------------------------*
*& Deleting a line after the current line
*&---------------------------------------------------------------------*

"The example deletes a line after the current line using a
"DELETE statement and the INDEX addition. The index value
"is specified using the current sy-tabix value + 1.
"The 'num' value in the resulting internal table includes
"the sy-tabix value.

itab = itab_original.
LOOP AT itab ASSIGNING <fs>.
  tabix = sy-tabix.
  <fs>-num = tabix.
  DELETE itab INDEX tabix + 1.
ENDLOOP.

*Internal table content:
*TEXT    NUM
*1       1
*3       2
*5       3
*7       4
*9       5

*&---------------------------------------------------------------------*
*& Inserting a line before the current line
*&---------------------------------------------------------------------*

"The example insert a line before the currently processed line using
"an INSERT statement. The current sy-tabix value is used as INDEX value,
"moving down the currently processed table line one position.
"In that case, the sy-tabix value increases accordingly.
"Logic:
"- For example, the first line is processed, sy-tabix has the value 1.
"- A line is inserted at this position, moving down the currently processed line
"  one position. The moved line is then in the second position (as a new line exists
"  in the first position).
"- In the next loop pass, the loop is continued with the third line, i.e.
"  sy-tabix has the value 3 in the second loop pass.
"The example includes modifications of the table components. The 'num' value
"is assigned the table index value after inserting the new line. The
"'num' value of existing table lines includes the value of the index before
"inserting the new line + 1.

itab = itab_original.
FIELD-SYMBOLS <line> TYPE s_loop_mod.
DATA new_line_counter TYPE i.
DATA tabix_copy TYPE i.

LOOP AT itab ASSIGNING <fs>.
  tabix = sy-tabix.
  new_line_counter += 1.

  "Asserting that sy-tabix value has changed accordingly.
  IF tabix <> 1.
    ASSERT tabix = tabix_copy + 2.
  ENDIF.

  DATA(new_line_text) = |---- New line { new_line_counter } ----|.
  INSERT VALUE #( text = new_line_text ) INTO itab INDEX tabix ASSIGNING <line>.

  DATA(idx_new) = line_index( itab[ text = new_line_text num = 0 ] ).
  <line>-num = idx_new.

  DATA(idx_existing) = line_index( itab[ text = <fs>-text num = 0 ] ).
  DATA(new_text) = |{ <fs>-text }(existing line, index before insertion: { tabix })|.
  <fs>-text = new_text.
  <fs>-num = idx_existing.

  tabix_copy = tabix.
ENDLOOP.

*Internal table content:
*TEXT                                              NUM
*---- New line 1 ----                              1
*1 (existing line, index before insertion: 1)      2
*---- New line 2 ----                              3
*2 (existing line, index before insertion: 3)      4
*---- New line 3 ----                              5
*3 (existing line, index before insertion: 5)      6
*---- New line 4 ----                              7
*4 (existing line, index before insertion: 7)      8
*---- New line 5 ----                              9
*5 (existing line, index before insertion: 9)      10
*---- New line 6 ----                              11
*6 (existing line, index before insertion: 11)     12
*---- New line 7 ----                              13
*7 (existing line, index before insertion: 13)     14
*---- New line 8 ----                              15
*8 (existing line, index before insertion: 15)     16
*---- New line 9 ----                              17
*9 (existing line, index before insertion: 17)     18
*---- New line 10 ----                             19
*10 (existing line, index before insertion: 19)    20

*&---------------------------------------------------------------------*
*& Deleting a line before the current line
*&---------------------------------------------------------------------*

"The example explores the deletion of a line before the currently
"processed line. The previous line in the table is deleted if
"the value of 'text' (an integer was inserted) is an even number.
"The DELETE statement specifies the index with the current sy-tabix
"value - 1. On deletion, the sy-tabix value is decreased accordingly.
"Before a potential deletion, the currently processed table line is
"copied to another table to visualize the current sy-tabix value in
"the 'num' component.

itab = itab_original.
DATA itab_copy LIKE itab.

LOOP AT itab ASSIGNING <fs>.
    tabix = sy-tabix.

    <fs>-num = tabix.
    INSERT <fs> INTO TABLE itab_copy.

    TRY.
      IF CONV i( <fs>-text ) MOD 2 = 0.
        DELETE itab INDEX tabix - 1.
      ENDIF.
     CATCH cx_sy_conversion_no_number.
    ENDTRY.

ENDLOOP.

*Internal table content (itab):
*TEXT    NUM
*2       2
*4       3
*6       4
*8       5
*10      6

*Internal table content (itab_copy):
*TEXT    NUM
*1       1
*2       2
*3       2
*4       3
*5       3
*6       4
*7       4
*8       5
*9       5
*10      6

*&---------------------------------------------------------------------*
*& Deleting the currently processed table line
*&---------------------------------------------------------------------*

"The example explores deleting the currently processed table line using
"a string table. So, the DELETE statement specifies the current sy-tabix
"value for INDEX. In that case, the next line moves up one position, and
"the sy-tabix value remains the same, i.e. when sy-tabix is 2, and the
"line is deleted, the value remains 2 and processes the line moved up.

"Creating and populating a demo internal table
DATA(str_tab) = VALUE string_table( ( `a` ) ( `#` ) ( `c` ) ( `#` ) ( `e` )
                                    ( `f` ) ( `g` ) ( `#` ) ( `i` ) ( `j` ) ).

LOOP AT str_tab REFERENCE INTO DATA(dref).
  tabix = sy-tabix.
  IF dref->* CS `#`.
    DELETE str_tab INDEX tabix.
  ENDIF.
ENDLOOP.

*Internal table content:
*a
*c
*e
*f
*g
*i
*j

*&---------------------------------------------------------------------*
*& Statements clearing the entire internal table are not allowed in loops
*&---------------------------------------------------------------------*

"The entire internal table cannot be deleted within loops.
"The following statements commented out are not possible.
LOOP AT str_tab REFERENCE INTO dref.
  "CLEAR str_tab.
  "str_tab = VALUE #( ).
ENDLOOP.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>


## Modifying Internal Table Content

[`MODIFY [TABLE]`](https://help.sap.com/docs/abap-cloud/abap-keyword/modify-itab) statements provide multiple ways of changing the content of single and multiple table lines by specifying the table key or a table index, without first reading the lines into a target area. Apart from the statements that directly modify internal table lines, several other methods are available for changing table content. This section includes a selection of these methods.

The following example covers these aspects:
- `MODIFY [TABLE]` statements
  - Modifying table lines based on key values
  - Setting the sy-subrc value
  - `MODIFY` statements with standard tables defining empty keys
  - Modifying table lines via the index
  - Restricting the components modified using the `TRANSPORTING` addition
  - Modifications with the `USING KEY` addition concerning primary and secondary table keys, including modifications within loops using `loop_key`
  - Pitfalls of modifying table content related to keys
  - Modifying a line using `MODIFY` and assigning a field symbol or setting a data reference
  - Modifying multiple table lines with `MODIFY` statements
- Modifying read table lines in the context of `READ TABLE` statements
  - Directly modifying table line content enabled through field symbols or data reference variables as target areas
  - Indirectly modifying table lines by using a work area as the target area, followed by a `MODIFY` statement
  - The table line content modification options include value assignments with the component selector (and object component selector for data reference variables) and constructor expressions like `VALUE` and `CORRESPONDING`
- Directly modifying internal table content with table expressions
- Modifying table content within loops
  - Modifying all table lines
  - Restricting the table lines processed in loops to modify only a restricted set of table entries

> [!NOTE]  
> - The example code contains various comments to provide more details and descriptions in place. Note that you may achieve the same results through different means.
> - Table modification aspects may also be mentioned in the context of `READ TABLE` and `LOOP AT` statements as well as table expressions. Find more details, especially regarding syntax options, in the respective sections. They are not detailed out here.
> - Key fields of the primary table key of sorted and hashed tables are always read-only. If you try to modify a key field, a runtime error occurs. However, this is not checked until runtime. Find more information in the example.
> - Regarding `MODIFY` statements: 
>   - The system field `sy-subrc` is set to `0` if at least one line was changed. It is set to `4` if no lines were changed.
>   - `MODIFY` (and also `DELETE` and `INSERT`) statements can be specified with and without the `TABLE` addition. With `TABLE` means an index access. Without `TABLE` means an access via the table key.
>   - Do not confuse the ABAP statement `MODIFY` with the ABAP SQL statement [`MODIFY`](https://help.sap.com/docs/abap-cloud/abap-keyword/modify-writable-obj).

The following code snippet shows high-level syntax patterns. Find more details and an executable example in the collapsible section below.

``` abap
*&---------------------------------------------------------------------*
*& MODIFY [TABLE] statements
*&---------------------------------------------------------------------*

"Modifying table lines based on key values
"'line' represents an existing structure including key values. The line
"can also be created inline using constructor expressions.
MODIFY TABLE it FROM line.
MODIFY TABLE it FROM VALUE #( a = 1 b = 2 ... ).

"Modifying table lines via the index
"Note: 
"- It is only MODIFY, not MODIFY TABLE.
"- The example statement modifies the line with number 1 in the primary table index.
"- The order of additions may vary.
MODIFY it FROM line INDEX 1.

"Restricting the components modified using the TRANSPORTING addition
"Note: 
"- Without the TRANSPORTING addition, the entire line is changed.
"- In case of sorted and hashed tables, key values cannot be specified.
MODIFY TABLE it FROM line TRANSPORTING b c.

"Modifications with the USING KEY addition concerning primary and secondary table keys
"If the addition is not specified, the primary table key is used. Otherwise, it is 
"the explicitly specified table key that is used.
"The example statement with the explicitly specified primary table key has the same 
"effect as the statement 'MODIFY it FROM line INDEX 1.'.
MODIFY it FROM line USING KEY primary_key INDEX 1.

"Using a secondary table key and an index specification for the secondary table index. 
"The example also uses the TRANSPORTING addition to modify only specific fields.
MODIFY it FROM line USING KEY sec_key INDEX 1 TRANSPORTING c d.

"Modifying a line using MODIFY and assigning a field symbol or setting a data reference
"Both of the following examples specify the target inline.
MODIFY it INDEX 1 FROM line ASSIGNING FIELD-SYMBOL(<fs>).
MODIFY it INDEX 2 FROM line REFERENCE INTO DATA(dref).

"Modifying multiple lines in internal tables
"All lines matching the logical expression in the WHERE clause are modified
"as specified in 'line'.
"The additions TRANSPORTING and WHERE are both mandatory; USING KEY is optional.
MODIFY it FROM line TRANSPORTING b c WHERE a < 5.

*&---------------------------------------------------------------------*
*& Modifying read table lines in the context of READ TABLE statements
*&---------------------------------------------------------------------*

"Indirect modification using a subsequent MODIFY statement
READ TABLE it INDEX 1 INTO line.

IF sy-subrc = 0.
  "Modifying individual components using the component selector
  "Instead of assigning individual components, you can also use constructor expressions 
  "as shown below.
  line-comp1 = 'ABAP'.
  ...

  MODIFY TABLE it FROM line.
ENDIF.

"Direct modification
"Using a field symbol
READ TABLE it INDEX 1 ASSIGNING FIELD-SYMBOL(<line>).

IF sy-subrc = 0.
  "Instead of assigning individual components, using constructor expressions 
  "<line>-comp1 = 'ABAP'.
  "...  

  <line> = VALUE #( BASE <line> comp1 = ... comp2 = ... ).
ENDIF.  

"Using a data reference variable
READ TABLE it INDEX 1 REFERENCE INTO DATA(ref).

IF sy-subrc = 0.
  ref->* = VALUE #( BASE ref->* comp1 = ... comp2 = ... ).
ENDIF.

*&---------------------------------------------------------------------*
*& Table expressions
*&---------------------------------------------------------------------*

"Changing the entire table line of a standard table
it[ 1 ] = line.
it[ 1 ] = VALUE #( comp1 = ... comp2 = ... ).

"Changing the values of individual components
it[ 1 ]-comp1 = ...
it[ 2 ]-comp2 = ...
it[ 3 ]-comp3 = ...

*&---------------------------------------------------------------------*
*& Modifying table content within loops
*&---------------------------------------------------------------------*

"Modifying all table lines
"Indirect modification using a work area as target area and a MODIFY statement
LOOP AT it INTO DATA(wa).
  wa-comp1 = ...
  ...

  MODIFY it FROM wa.
ENDLOOP.

"Direct modification ...
"... using a field symbol as target area
LOOP AT it ASSIGNING FIELD-SYMBOL(<l>).  
  <l>-comp1 = ...  
  ...
ENDLOOP.

"... using a data reference variable as target area
LOOP AT it REFERENCE INTO DATA(r).  
  r->comp1 = ...
  ...  
ENDLOOP.

"Restricting the table lines processed in loops to modify only a 
"restricted set of table entries
"Using a WHERE condition to restrict the table lines to be looped across
LOOP AT it REFERENCE INTO r WHERE comp1 >= 3.
  r->comp2 = ...
  ...
ENDLOOP.

"Specifying the FROM and TO additions to set index values to
"restrict the table lines to be looped across.
"Note that you need not mandatorily specify both additions.
"When not specifying FROM, it means starting from 1. When not
"specifying TO, it means looping to the end of the table.
LOOP AT it REFERENCE INTO r FROM 2 TO 4.
  r->comp2 = ...
  ...
ENDLOOP.
```

Expand the following collapsible section for example code. To try it out, create a demo class named `zcl_demo_abap` and paste the code into it. Note that the example includes code in the global class and the CCIMP include (Local Types tab in ADT). After activation, choose *F9* in ADT to execute the class. The example is set up to display output in the console. For more information on the example, see the inline comments.

<details>
  <summary>🟢 Click to expand for example code</summary>
  <!-- -->

<br>


```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES:
      if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.

    TYPES: BEGIN OF s,
             comp1 TYPE i,
             comp2 TYPE c LENGTH 10,
             comp3 TYPE i,
             comp4 TYPE string,
           END OF s,
           BEGIN OF s4corr,
             comp1 TYPE i,
             comp2 TYPE c LENGTH 10,
             compy TYPE i,
             compz TYPE string,
           END OF s4corr.

    DATA: std_tab          TYPE TABLE OF s WITH EMPTY KEY,
          sorted_tab       TYPE SORTED TABLE OF s WITH UNIQUE KEY comp1,
          hashed_tab       TYPE HASHED TABLE OF s WITH UNIQUE KEY comp1,
          std_tab_w_keys   TYPE TABLE OF s WITH NON-UNIQUE KEY comp1
                                           WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp3,
          std_tab_w_uni_sk TYPE TABLE OF s WITH NON-UNIQUE KEY comp1
                                           WITH UNIQUE SORTED KEY sk COMPONENTS comp3,
          line             TYPE s,
          line4corr        TYPE s4corr.

    METHODS:
      m01_modify_table_from  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m02_modify_table_sy_subrc  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m03_modify_table_from_std_tab  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m04_modify_index  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m05_modify_transporting  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m06_modify_using_key  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m07_modify_key_pitfalls  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m08_modify_using_key_loop_key IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m09_modify_fs_dref  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m10_modify_multiple_lines  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m11_read_table_modify_target  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m12_table_expressions  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m13_modifications_in_loops  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m14_restrict_modif_in_loops  IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      prepare_itabs.

    CLASS-METHODS set_example_divider IMPORTING out  TYPE REF TO if_oo_adt_classrun_out
                                                text TYPE string.
ENDCLASS.


CLASS zcl_demo_abap IMPLEMENTATION.

  METHOD if_oo_adt_classrun~main.

    "Dynamically calling methods of the class
    "The method names are retrieved using RTTI. For more information, refer to the
    "Dynamic Programming ABAP cheat sheet.
    "Only those methods should be called that follow the naming convention M + digit.
    DATA(methods) = CAST cl_abap_classdescr( cl_abap_typedescr=>describe_by_object_ref( me ) )->methods.
    SORT methods BY name ASCENDING.

    LOOP AT methods INTO DATA(meth_wa).
      TRY.
          "The find function result indicates that the method name begins (offset = 0) with M and a digit.
          IF find( val = meth_wa-name pcre = `^M\d` case = abap_false ) = 0.
            "Preparing the demo internal tables before each method call
            prepare_itabs( ).

            CALL METHOD (meth_wa-name) EXPORTING out = out text = CONV string( meth_wa-name ).
          ENDIF.
        CATCH cx_root INTO DATA(error).
          out->write( error->get_text( ) ).
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.

  METHOD m01_modify_table_from.
    set_example_divider(  out = out text = |{ text }: Modifying table lines based on key values using MODIFY statements| ).

    "After FROM a line with a matching line type is expected.
    "The key values determine the line to be modified.

    "Populating a structure to have a line based on which an internal table
    "line is modified.
    "The line includes key values.
    line = VALUE #( comp1 = 1 comp2 = '###' comp3 = 555 comp4 = `ABAP` ).

    MODIFY TABLE sorted_tab FROM line.
    MODIFY TABLE hashed_tab FROM line.
    MODIFY TABLE std_tab_w_keys FROM line.

    "The following structure does not include all components. Therefore,
    "these values are initial and the existing component values in the
    "internal table are assigned the initial value.
    line = VALUE #( comp1 = 2 comp2 = '***' ).

    MODIFY TABLE sorted_tab FROM line.
    MODIFY TABLE hashed_tab FROM line.
    MODIFY TABLE std_tab_w_keys FROM line.

    "The line can also be constructed inline
    MODIFY TABLE sorted_tab FROM VALUE #( comp1 = 3 comp2 = 'ZZZ' comp3 = 123 comp4 = `YYY` ).
    MODIFY TABLE hashed_tab FROM VALUE #( comp1 = 3 comp2 = 'XXX' comp3 = 456 comp4 = `WWW` ).
    MODIFY TABLE std_tab_w_keys FROM VALUE #( comp1 = 3 comp2 = 'VVV' comp3 = 789 comp4 = `UUU` ).

    out->write( data = sorted_tab name = `sorted_tab` ).
    out->write( |\n| ).
    out->write( data = hashed_tab name = `hashed_tab` ).
    out->write( |\n| ).
    out->write( data = std_tab_w_keys name = `std_tab_w_keys` ).
  ENDMETHOD.

  METHOD m02_modify_table_sy_subrc.
    set_example_divider(  out  = out text = |{ text }: MODIFY statements and setting sy-subrc| ).

    line = VALUE #( comp1 = 1 comp2 = '###' comp3 = 555 comp4 = `ABAP` ).

    MODIFY TABLE sorted_tab FROM line.

    IF sy-subrc = 0.
      out->write( |sy-subrc value: { sy-subrc }| ).
      out->write( `Table line was modified` ).
    ELSE.
      out->write( |sy-subrc value: { sy-subrc }| ).
      out->write( `Table line was not modified` ).
    ENDIF.
    out->write( |\n| ).

    "The following example tries to modify a table line based
    "on a non-existant key.
    line = VALUE #( comp1 = 1000 ).

    MODIFY TABLE sorted_tab FROM line.

    IF sy-subrc = 0.
      out->write( |sy-subrc value: { sy-subrc }| ).
      out->write( `Table line was modified` ).
    ELSE.
      out->write( |sy-subrc value: { sy-subrc }| ).
      out->write( `Table line was not modified` ).
    ENDIF.
    out->write( |\n| ).
    out->write( |\n| ).

    out->write( data = sorted_tab name = `sorted_tab` ).

  ENDMETHOD.

  METHOD m03_modify_table_from_std_tab.
    set_example_divider(  out  = out text = |{ text }: MODIFY TABLE statements with standard tables defining empty keys| ).

    "Note:
    "- Such statements should be avoided due to their non-intuitive semantics.
    "- These statements always modify the first line of the table.
    "- A syntax warning is displayed. The statements are included in the example
    "  only for illustration purposes.

    "Although the line with comp1, for example, is not found, the first line
    "is modified by default.

    "To check out the behavior, uncomment the code.

*    line = VALUE #( comp1 = 100 comp2 = 'AAA' comp3 = 1000 comp4 = `BBB` ).
*
*    MODIFY TABLE std_tab FROM line.
*
*    out->write( data = std_tab name = `std_tab` ).
*    out->write( |\n| ).
*
*    line = VALUE #( comp1 = 200 comp2 = 'CCC' comp3 = 2000 comp4 = `DDD` ).
*
*    MODIFY TABLE std_tab FROM line.
*
*    out->write( data = std_tab name = `std_tab` ).

  ENDMETHOD.

  METHOD m04_modify_index.
    set_example_divider(  out  = out text = |{ text }: Modifications via index using MODIFY| ).

    "Note that when using the INDEX addition, the statement is MODIFY, not MODIFY TABLE.

    line = VALUE #( comp1 = 100 comp2 = 'AA' comp3 = 1000 comp4 = `BB` ).

    "Modifying the first line according to the primary table index.
    "Note the standard table with empty key. Unlike shown in another method, this modify
    "operations work for these tables as the concrete index is specified.
    MODIFY std_tab INDEX 5 FROM line.

    MODIFY std_tab_w_keys INDEX 4 FROM line.

    out->write( data = std_tab name = `std_tab` ).
    out->write( |\n| ).
    out->write( data = std_tab_w_keys name = `std_tab_w_keys` ).

    "--- Note ---
    "- The previous examples illustrate table line modification based on an
    "  existing line. In that line, all components are specified, including the
    "  primary key field (which is in the case above true for the second standard
    "  specifying a concrete primary table key). Primary table key fields are not
    "  write-protected. These fields are non-unique by default.
    "- In case of sorted and hashed tables, their primary key fields are write-protected
    "  and cannot be modified. Therefore, the following, commented out statements
    "  would cause a runtime error.
    "- See the examples about the TRANSPORTING addition, with which key fields can
    "  be excluded. Without the TRANSPORTING addition, all table line components
    "  are modified.
    "- In case of the example statement using the hashed table, a runtime error is
    "  caused since explicit or implicit index operations cannot be used on hashed
    "  tables (regarding the primary table index).

*    MODIFY sorted_tab INDEX 3 FROM line.

*    MODIFY hashed_tab INDEX 2 FROM line.

  ENDMETHOD.

  METHOD m05_modify_transporting.
    set_example_divider(  out  = out text = |{ text }: Modifications using the TRANSPORTING addition| ).

    "Note:
    "- The TRANSPORTING addition can be used to restrict the components to be modified.
    "- If TRANSPORTING is not specified, all components are respected for modification.
    "- Key fields of the primary table key in sorted and hashed tables are read-only and,
    "  thus, write-protected. In such cases, using the TRANSPORTING addition is useful to
    "  exnclude the key fields.
    "- Key fields of the secondary table key are only read-only when the key is actually
    "  used.

    line = VALUE #( comp1 = 100 comp2 = 'ABC' comp3 = 1000 comp4 = `DEF` ).

    "Index-based modification of a line of a standard table defining an empty key
    "The TRANSPORTING addition only specifies some of the fields. The others
    "remain unmodified.
    MODIFY std_tab INDEX 1 FROM line TRANSPORTING comp1 comp4.

    "Key-based modification of a line of a standard table defining a primary table key
    "and restricting the value assignment using TRANSPORTING
    line = VALUE #( comp1 = 2 comp2 = 'GHI' comp3 = 1000 comp4 = `JKL` ).
    MODIFY TABLE std_tab_w_keys FROM line TRANSPORTING comp2.

    "Index-based modification of a line of a sorted table and excluding
    "the key field.
    line = VALUE #( comp1 = 100 comp2 = 'MNO' comp3 = 1000 comp4 = `PQR` ).
    MODIFY sorted_tab INDEX 5 FROM line TRANSPORTING comp2 comp3 comp4.

    line = VALUE #( comp1 = 5 comp2 = 'STU' comp3 = 1000 comp4 = `VWX` ).

    "Not possible due to the key field protection
    "MODIFY TABLE hashed_tab FROM line TRANSPORTING comp1 comp2.

    MODIFY TABLE hashed_tab FROM line TRANSPORTING comp2 comp3.

    out->write( data = std_tab name = `std_tab` ).
    out->write( |\n| ).
    out->write( data = std_tab_w_keys name = `std_tab_w_keys` ).
    out->write( |\n| ).
    out->write( data = sorted_tab name = `sorted_tab` ).
    out->write( |\n| ).
    out->write( data = hashed_tab name = `hashed_tab` ).
  ENDMETHOD.

  METHOD m06_modify_using_key.
    set_example_divider(  out  = out text = |{ text }: Modifications using the USING KEY addition (1)| ).

    "Note:
    "If the USING KEY addition is not specified, the primary table key is used by default.
    "Otherwise, it is the explicitly specified table key that is used.

    line = VALUE #( comp1 = 100 comp2 = 'ABC' comp3 = 1000 comp4 = `DEF` ).

    "Specifying the primary table key explicitly using the predefined name primary_key
    MODIFY std_tab_w_keys USING KEY primary_key INDEX 1 FROM line.
    DATA(mod1) = std_tab_w_keys[ 1 ].

    "The result corresponds to the following statement. The primary table
    "key is used by default.
    MODIFY std_tab_w_keys INDEX 1 FROM line.
    DATA(mod2) = std_tab_w_keys[ 1 ].

    ASSERT mod1 = mod2.

    "The following statement is not possible as the primary table key field
    "is write-protected.
*    MODIFY sorted_tab USING KEY primary_key INDEX 4 FROM line.

    "Using the TRANSPORTING addition to exclude the secondary table key component
    MODIFY sorted_tab USING KEY primary_key INDEX 4 FROM line TRANSPORTING comp2 comp3 comp4.

    "Specifying a secondary table key
    "The following statement is not possible as it would overwrite the
    "secondary table key's value.
*    MODIFY std_tab_w_keys USING KEY sk INDEX 1 FROM line.

    "Using the TRANSPORTING addition to exclude the secondary table key component
    "Note: In the example table, the secondary table key (comp3) is a non-unique sorted key.
    "Therefore (and due to the demo table content), note the modified table line, which
    "is the last line in the example table. The secondary table index is used here. Since
    "the original comp3 value is 1 it comes first in the table index.
    line = VALUE #( comp1 = 99 comp2 = 'GHI' comp3 = 999 comp4 = `JKL` ).
    MODIFY std_tab_w_keys USING KEY sk INDEX 1 FROM line TRANSPORTING comp1 comp2 comp4.

    out->write( data = std_tab_w_keys name = `std_tab_w_keys` ).
    out->write( |\n| ).
    out->write( data = sorted_tab name = `sorted_tab` ).
  ENDMETHOD.

  METHOD m07_modify_key_pitfalls.
    set_example_divider(  out  = out text = |{ text }: Pitfalls when modifying table content regarding keys| ).

    "This example highlights pitfalls regarding duplicate keys
    "when modifying internal table content.

    "The following line specifies a value for the secondary table key
    "component comp3 that already exists.
    line = VALUE #( comp1 = 2 comp2 = 'ABC' comp3 = 1 comp4 = `DEF` ).

    "Avoiding to run the first statement. It will cause a runtime error.
    "Instead, running the second statement that includes the TRANSPORTING
    "addition, excluding comp3.
    IF 1 = 2.
      MODIFY TABLE std_tab_w_uni_sk FROM line.
    ELSE.
      MODIFY TABLE std_tab_w_uni_sk FROM line TRANSPORTING comp1 comp2 comp4.
    ENDIF.

    "The following example highlights pitfalls regarding write-protected
    "key fields when modifying internal table content.

    "The first statement would try to change a write-protected key field.
    "Instead, running the second statement that includes the TRANSPORTING
    "addition, excluding comp1.
    IF 1 = 2.
      MODIFY TABLE sorted_tab FROM line.
    ELSE.
      MODIFY TABLE sorted_tab FROM line TRANSPORTING comp2 comp3 comp4.
    ENDIF.

    "Secondary table key fields are only read-only when using the key.
    "Otherwise, the fields can be modified.
    line = VALUE #( comp1 = 1 comp2 = 'GHI' comp3 = 100 comp4 = `JKL` ).

    "Comparing the behavior of the following two statements with internal
    "tables defining a primary table key and one that also specifies
    "a secondary table key.

    "The statement with the table defining a unique secondary table key cannot
    "be specified. A syntax error is displayed, therefore, the line is commented
    "out.
*    MODIFY std_tab_w_uni_sk USING KEY sk INDEX 4 FROM line.

    "In contrast, the following example statement uses a table that defines a unique
    "primary table key. It optionally specifies the USING KEY addition with the
    "default primary key name primary_key. This statement does not show a syntax error.
    "The key overwriting is only checked until runtime. The statement is not to be
    "run as it would cause a runtime error because the key fields are
    "write-protected.
    IF 1 = 2.
      MODIFY sorted_tab USING KEY primary_key INDEX 4 FROM line.
    ELSE.
      MODIFY sorted_tab USING KEY primary_key INDEX 4 FROM line TRANSPORTING comp2 comp3 comp4.
    ENDIF.

    out->write( data = std_tab_w_uni_sk name = `std_tab_w_uni_sk` ).
    out->write( |\n| ).
    out->write( data = sorted_tab name = `sorted_tab` ).
  ENDMETHOD.

  METHOD m08_modify_using_key_loop_key.
    set_example_divider(  out  = out text = |{ text }: Modifications using the USING KEY addition and modifications within loops using loop_key (2)| ).

    line = VALUE #( comp1 = 100 comp2 = 'ABC' comp3 = 1000 comp4 = `DEF` ).

    "Index-based modification using the primary table index
    "Specifying the primary table key explicitly using the predefined name primary_key
    MODIFY std_tab_w_keys USING KEY primary_key INDEX 1 FROM line.

    line = VALUE #( comp1 = 200 comp2 = 'GHI' comp3 = 2000 comp4 = `JKL` ).

    "Index-based modification using the secondary table index
    "Without the TRANSPORTING addition and excluding the secondary table key comp3, the
    "statement would show a syntax error.
    MODIFY std_tab_w_keys USING KEY sk INDEX 1 FROM line TRANSPORTING comp1 comp2 comp4.

    line = VALUE #( comp1 = 3 comp2 = 'MNO' comp3 = 3000 comp4 = `PQR` ).

    "Key-based modification using the primary table key
    MODIFY TABLE std_tab_w_keys USING KEY primary_key FROM line.

    line = VALUE #( comp1 = 400 comp2 = 'STU' comp3 = 4 comp4 = `VWX` ).

    "Key-based modification using the secondary table key
    MODIFY TABLE std_tab_w_keys USING KEY sk FROM line.

    out->write( data = std_tab_w_keys name = `std_tab_w_keys` ).
    out->write( |\n| ).

    "Resetting the table content
    prepare_itabs( ).

    "----------- USING KEY loop_key addition -----------

    "Notes:
    "- Specifying MODIFY ... USING KEY loop_key is required if the table key used by
    "  the LOOP statement is specified explicitly. Otherwise, the addition USING KEY
    "  loop_key is optional.
    "- The effect is that the current table line of the loop pass is modified.
    "- loop_key is a predefined name and must be used.

    "LOOP statement specifying the primary table key explicitly
    LOOP AT std_tab_w_keys INTO DATA(wa) USING KEY primary_key.
      wa-comp2 = 'A' && sy-tabix.
      wa-comp4 = 'B' && sy-tabix.

      "Unlike the next example, this statement is possible without the TRANSPORTING
      "addition regarding the secondary table key. Nevertheless, it is specified
      "to have similar examples. In the example case, the secondary table key
      "is a non-unique sorted key here. So, uniqueness of the key in case of
      "overwriting is not an issue in the example case.
      MODIFY std_tab_w_keys USING KEY loop_key FROM wa TRANSPORTING comp2 comp4.

      "This statement is not possible. loop_key must be specified.
*      MODIFY std_tab_w_keys USING KEY primary_key FROM wa TRANSPORTING comp2 comp4.
    ENDLOOP.

    out->write( data = std_tab_w_keys name = `std_tab_w_keys` ).
    out->write( |\n| ).
    "Resetting the table content
    prepare_itabs( ).

    "LOOP statement specifying the secondary table key explicitly
    LOOP AT std_tab_w_keys INTO wa USING KEY sk.
      wa-comp2 = 'C' && sy-tabix.
      wa-comp4 = 'D' && sy-tabix.

      "This statement is not possible without the TRANSPORTING addition
      "due to the secondary table key whose overwriting should be prevented.
      MODIFY std_tab_w_keys USING KEY loop_key FROM wa TRANSPORTING comp2 comp4.

      "This statement is not possible. loop_key must be specified.
*      MODIFY std_tab_w_keys USING KEY sk FROM wa TRANSPORTING comp2 comp4.
    ENDLOOP.

    out->write( data = std_tab_w_keys name = `std_tab_w_keys` ).
  ENDMETHOD.

  METHOD m09_modify_fs_dref.
    set_example_divider(  out  = out text = |{ text }: Modifying a line and assigning a field symbol or setting a data reference| ).

    "When you modify single table lines using MODIFY [TABLE], you can
    "assign the successfully modified line to a field symbol or set it
    "to a data reference variable.

    "--- Assigning the line to a field symbol ---

    FIELD-SYMBOLS <fs1> LIKE LINE OF std_tab.
    line = VALUE #( comp1 = 100 comp2 = 'ABC' comp3 = 1000 comp4 = `DEF` ).
    MODIFY std_tab INDEX 1 FROM line ASSIGNING <fs1>.

    "Using inline declaration
    line = VALUE #( comp1 = 200 comp2 = 'GHI' comp3 = 2000 comp4 = `JKL` ).
    MODIFY std_tab INDEX 2 FROM line ASSIGNING FIELD-SYMBOL(<fs2>).

    "--- Setting the line to a data reference variable ---

    DATA dref1 TYPE REF TO s.
    line = VALUE #( comp1 = 300 comp2 = 'MNO' comp3 = 3000 comp4 = `PQR` ).
    MODIFY std_tab INDEX 3 FROM line REFERENCE INTO dref1.

    "Using inline declaration
    line = VALUE #( comp1 = 400 comp2 = 'STU' comp3 = 4000 comp4 = `VWX` ).
    MODIFY std_tab INDEX 4 FROM line REFERENCE INTO DATA(dref2).

    out->write( data = <fs1> name = `<fs1>` ).
    out->write( |\n| ).
    out->write( data = <fs2> name = `<fs2>` ).
    out->write( |\n| ).
    out->write( data = dref1->* name = `dref1->*` ).
    out->write( |\n| ).
    out->write( data = dref2->* name = `dref2->*` ).
    out->write( |\n| ).

    "--- Examples where the assignment/setting is unsuccessful ---
    MODIFY std_tab INDEX 123 FROM line ASSIGNING FIELD-SYMBOL(<fs3>).
    IF sy-subrc = 0.
      out->write( `Assignment successful` ).
    ELSE.
      out->write( `Assignment not successful` ).
    ENDIF.
    out->write( |\n| ).

    MODIFY std_tab INDEX 123 FROM line REFERENCE INTO DATA(dref3).
    IF sy-subrc = 0.
      out->write( `Reference setting successful` ).
    ELSE.
      out->write( `Reference setting not successful` ).
    ENDIF.
    out->write( |\n| ).

    "The ASSIGNING FIELD-SYMBOL addition also supports ELSE UNASSIGN
    FIELD-SYMBOLS <fs4> LIKE LINE OF std_tab.

    "Assigning a line to the field symbol to ensure that is assigned
    "before the MODIFY statements below
    ASSIGN line TO <fs4>.
    IF sy-subrc = 0.
      out->write( `Assignment successful` ).
    ELSE.
      out->write( `Assignment not successful` ).
    ENDIF.
    out->write( |\n| ).

    "The following example shows two unsuccessful assignments after specifying
    "a non-existent table line using INDEX. In the first loop pass, the ELSE
    "UNASSIGN addition is not specified. That means, although the modification
    "was not successful, the field symbol is still assigned. This is not the
    "case after the MODIFY statement in the second loop pass when specifying
    "ELSE UNASSIGN.
    DO 2 TIMES.
      out->write( |------------- Loop pass { sy-index } -------------| ).
      out->write( |\n| ).

      IF sy-index = 1.
        MODIFY std_tab INDEX 123 FROM line ASSIGNING <fs4>.
      ELSE.
        MODIFY std_tab INDEX 123 FROM line ASSIGNING <fs4> ELSE UNASSIGN.
      ENDIF.

      IF sy-subrc = 0.
        out->write( `Assignment with MODIFY successful` ).
      ELSE.
        out->write( `Assignment with MODIFY not successful` ).
      ENDIF.
      out->write( |\n| ).

      IF <fs4> IS ASSIGNED.
        out->write( `Field symbol is assigned` ).
      ELSE.
        out->write( `Field symbol is not assigned` ).
      ENDIF.
      out->write( |\n| ).
    ENDDO.
  ENDMETHOD.

  METHOD m10_modify_multiple_lines.
    set_example_divider(  out  = out text = |{ text }: Modifying multiple table lines using MODIFY statements| ).

    "Modifying multiple lines in internal tables is possible using MODIFY statements.
    "The additions TRANSPORTING and WHERE are both mandatory. USING KEY is optional.
    "All lines matching the logical expression in the WHERE clause are modified
    "based on the values a line.

    line = VALUE #( comp1 = 123 comp2 = '###' comp3 = 123 comp4 = `***` ).

    MODIFY std_tab_w_keys FROM line TRANSPORTING comp2 comp4 WHERE comp1 <= 3.

    MODIFY sorted_tab FROM line TRANSPORTING comp2 comp4 WHERE comp1 IS NOT INITIAL.

    out->write( data = std_tab_w_keys name = `std_tab_w_keys` ).
    out->write( |\n| ).
    out->write( data = sorted_tab name = `sorted_tab` ).
  ENDMETHOD.

  METHOD m11_read_table_modify_target.
    set_example_divider(  out  = out text = |{ text }: Modifying internal table content in the context of READ TABLE statements| ).

    "The examples here deal with modifying internal table content in the context of READ TABLE statements.
    "The described use case is to modify the content of read table lines.
    "When choosing field symbols or data reference variables as target areas, you can directly modify the
    "table line content. When choosing a work area as target area, you can indirectly modify the table line,
    "e.g. by modifying the copied values in the work area and then modifying the internal table based on
    "the changed values and a MODIFY statement.

    "The examples use the following for modifying field values:
    "- Component selector
    "- Constructor expressions such as VALUE and CORRESPONDING

    "Indirect modification using a subsequent MODIFY statement
    READ TABLE sorted_tab INDEX 1 INTO line.

    "Modifying individual components using the component selector
    "comp1 is not modified in the example as it is a write-protected key field.
    line-comp2 = 'AB'.
    line-comp3 = 100.
    line-comp4 = `CD`.

    MODIFY TABLE sorted_tab FROM line.

    "Direct modification
    "Using a field symbol
    READ TABLE sorted_tab INDEX 2 ASSIGNING FIELD-SYMBOL(<fs>).

    <fs>-comp2 = 'EF'.
    <fs>-comp3 = 200.
    <fs>-comp4 = `GH`.

    "Using a data reference variable
    READ TABLE sorted_tab INDEX 3 REFERENCE INTO DATA(dref).

    "Using the object component selector in case of dereferencing ...
    dref->comp2 = 'IJ'.
    dref->comp3 = 300.
    "... which is a more comfortable option compared to using the
    "dereferencing and component selector operators in the following way.
    dref->*-comp4 = `KL`.

    "Using constructor expressions
    "The following example uses a standard table that modifies the entire table line.
    READ TABLE std_tab INDEX 1 INTO line.

    line = VALUE #( comp1 = 100 comp2 = 'AB' comp3 = 1000 comp4 = `CD` ).
    MODIFY std_tab INDEX 1 FROM line.

    "Specifying the constructor expression inline
    MODIFY std_tab INDEX 2 FROM VALUE #( comp1 = 200 comp2 = 'EF' comp3 = 2000 comp4 = `GH` ).

    "Using the BASE addition (see below)
    MODIFY std_tab INDEX 3 FROM VALUE #( BASE line comp3 = 3000 comp4 = `IJ` ).

    "The following example uses a sorted table.
    READ TABLE sorted_tab INDEX 4 REFERENCE INTO dref.

    "Key values are write-protected. Using the BASE addition, the not specified
    "components (including the key component) are retained and not modified.
    dref->* = VALUE #( BASE dref->* comp3 = 400 comp4 = `MN` ).

    READ TABLE sorted_tab INDEX 5 ASSIGNING <fs>.
    <fs> = VALUE #( BASE <fs> comp3 = 500 comp4 = `OP` ).

    out->write( data = std_tab name = `std_tab` ).
    out->write( |\n| ).
    out->write( data = sorted_tab name = `sorted_tab` ).
    out->write( |\n| ).

    "The following examples use the CORRESPONDING operator
    "For that purpose a demo line has an incompatible type. Some fields have
    "identical names, some have not.
    line4corr = VALUE #( comp1 = 12 comp2 = 'ZY' compy = 34 compz = `XW` ).

    "Standard table, modifying the entire line
    READ TABLE std_tab_w_keys INDEX 1 INTO line.
    line = CORRESPONDING #( line4corr ).
    MODIFY std_tab_w_keys INDEX 1 FROM line.

    READ TABLE std_tab_w_keys INDEX 2 INTO line.
    line4corr = VALUE #( comp1 = 56 comp2 = 'VU' compy = 78 compz = `TS` ).
    MODIFY std_tab_w_keys INDEX 2 FROM CORRESPONDING #( line4corr ).

    "Applying a mapping for the non-identical components
    READ TABLE std_tab_w_keys INDEX 3 INTO line.
    line4corr = VALUE #( comp1 = 90 comp2 = 'RQ' compy = 12 compz = `PO` ).
    line = CORRESPONDING #( line4corr MAPPING comp3 = compy comp4 = compz ).
    MODIFY std_tab_w_keys INDEX 3 FROM line.

    "EXCEPT addition (MAPPING can but need not be specified too)
    READ TABLE std_tab_w_keys INDEX 4 INTO line.
    line4corr = VALUE #( comp1 = 98 comp2 = 'NM' compy = 76 compz = `LK` ).
    line = CORRESPONDING #( line4corr MAPPING comp3 = compy comp4 = compz EXCEPT comp2 ).
    MODIFY std_tab_w_keys INDEX 4 FROM line.

    "Hahsed table, modifying components, excluding the key fields
    READ TABLE hashed_tab WITH KEY comp1 = 1 INTO line.
    line4corr = VALUE #( comp1 = 11 comp2 = 'AB' compy = 22 compz = `CD` ).
    "Using BASE to retain the key value
    line = CORRESPONDING #( BASE ( line ) line4corr MAPPING comp3 = compy comp4 = compz EXCEPT comp1 ).
    MODIFY TABLE hashed_tab FROM line.

    out->write( data = std_tab_w_keys name = `std_tab_w_keys` ).
    out->write( |\n| ).
    out->write( data = hashed_tab name = `hashed_tab` ).
  ENDMETHOD.

  METHOD m12_table_expressions.
    set_example_divider(  out  = out text = |{ text }: Modifying internal table content using table expressions| ).

    "Changing the entire table line of a standard table
    line = VALUE #( comp1 = 100 comp2 = 'AB' comp3 = 1000 comp4 = `CD` ).

    std_tab[ 1 ] = line.

    "Note: See further approaches using constructor expressions in the method
    "that includes READ TABLE statements. These approaches are not detailed out
    "here.
    std_tab[ 2 ] = VALUE #( comp1 = 200 comp2 = 'EF' comp3 = 2000 comp4 = `GH` ).

    "Changing the values of individual components
    std_tab[ 3 ]-comp2 = 'IJ'.
    std_tab[ 3 ]-comp4 = `KL`.
    std_tab[ 4 ]-comp3 = 4000.

    "Changing the entire line is not possible for tables with unique keys
*    sorted_tab[ 1 ] = line.

    "Changing individual non-key fields
    sorted_tab[ 1 ]-comp2 = 'AB'.
    sorted_tab[ 2 ]-comp3 = 3000.

    "Multiple table expression specifications for the same line is not advisable
    "due to the repeated read access
    "Alternatively, you may want, for example, set the line to a data reference variable
    "or assign it to a field symbol.
    DATA(dref) = REF #( sorted_tab[ 3 ] ).
    dref->comp2 = 'CD'.
    dref->comp3 = 3000.
    dref->comp4 = `EF`.

    ASSIGN sorted_tab[ 4 ] TO FIELD-SYMBOL(<fs>).
    <fs>-comp2 = 'GH'.
    <fs>-comp3 = 4000.
    <fs>-comp4 = `IJ`.

    out->write( data = std_tab name = `std_tab` ).
    out->write( |\n| ).
    out->write( data = sorted_tab name = `sorted_tab` ).
  ENDMETHOD.

  METHOD m13_modifications_in_loops.
    set_example_divider(  out  = out text = |{ text }: Modifying table content in all table rows in a loop| ).

    "LOOP AT statements without any additions regarding restrictions (WHERE condition or
    "index specifications) loop over the entire table, enabling the modification of
    "all table lines.

    "Indirect modification using a work area as target area and a MODIFY statement
    LOOP AT sorted_tab INTO DATA(wa).
      wa-comp2 = 'A' && sy-tabix.
      wa-comp3 = sy-tabix.
      wa-comp4 = 'B' && sy-tabix.

      MODIFY sorted_tab FROM wa.
    ENDLOOP.

    "Direct modification using a field symbol as target area
    DATA count TYPE i.
    LOOP AT hashed_tab ASSIGNING FIELD-SYMBOL(<fs>).
      count += 1.
      <fs>-comp2 = 'C' && count.
      "Note: No primary table index in case of hashed table. Therefore,
      "the sy-tabix value is initial.
      <fs>-comp3 = sy-tabix.
      <fs>-comp4 = 'D' && count.
    ENDLOOP.

    "Direct modification using a data reference variable as target area
    LOOP AT std_tab REFERENCE INTO DATA(dref).
      "Key field in standard tables not write-protected
      dref->comp1 = sy-tabix.
      dref->comp2 = 'E' && sy-tabix.
      dref->comp3 = sy-tabix.
      dref->comp4 = 'F' && sy-tabix.
    ENDLOOP.

    out->write( data = sorted_tab name = `sorted_tab` ).
    out->write( |\n| ).
    out->write( data = hashed_tab name = `hashed_tab` ).
    out->write( |\n| ).
    out->write( data = std_tab name = `std_tab` ).
  ENDMETHOD.

  METHOD m14_restrict_modif_in_loops.
    set_example_divider(  out  = out text = |{ text }: Sequentially modify table content restricting the lines that are looped across| ).

    "The examples only use data reference variables as target area.

    "Using a WHERE condition to restrict the table lines to be looped across
    LOOP AT std_tab REFERENCE INTO DATA(dref) WHERE comp1 >= 3.
      dref->comp2 = 'G' && sy-tabix.
      dref->comp3 = sy-tabix.
      dref->comp4 = 'H' && sy-tabix.
    ENDLOOP.

    "Specifying the FROM and TO additions to set index values to
    "restrict the table lines to be looped across.
    "Note that you need not mandatorily specify both additions.
    "When not specifying FROM, it means starting from 1. When not
    "specifying TO, it means looping to the end of the table.
    LOOP AT sorted_tab REFERENCE INTO dref FROM 2 TO 4.
      dref->comp2 = 'I' && sy-tabix.
      dref->comp3 = sy-tabix.
      dref->comp4 = 'J' && sy-tabix.
    ENDLOOP.

    out->write( data = sorted_tab name = `sorted_tab` ).
    out->write( |\n| ).
    out->write( data = hashed_tab name = `hashed_tab` ).
  ENDMETHOD.

  METHOD set_example_divider.
    out->write( |\n| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |*& { text }| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |\n| ).
    out->write( |\n| ).
  ENDMETHOD.

  METHOD prepare_itabs.
    std_tab = VALUE #( ( comp1 = 1 comp2 = 'a' comp3 = 5 comp4 = `f` )
                       ( comp1 = 2 comp2 = 'b' comp3 = 4 comp4 = `g` )
                       ( comp1 = 3 comp2 = 'c' comp3 = 3 comp4 = `h` )
                       ( comp1 = 4 comp2 = 'd' comp3 = 2 comp4 = `i` )
                       ( comp1 = 5 comp2 = 'e' comp3 = 1 comp4 = `j` ) ).

    sorted_tab = std_tab.
    hashed_tab = std_tab.
    std_tab_w_keys = std_tab.
    std_tab_w_uni_sk = std_tab.
  ENDMETHOD.
ENDCLASS.
```

</details> 

<p align="right"><a href="#top">⬆️ back to top</a></p>

## Deleting Internal Table Content

You can use [`DELETE`](https://help.sap.com/docs/abap-cloud/abap-keyword/delete-itab) statements to delete single and multiple lines in internal tables. The following additions can be used: `USING KEY` (for specifying a table key), `FROM`/`TO` (for specifying row ranges), `STEP` (for specifying the step size), and `WHERE` (for specifying conditions).

``` abap
*&---------------------------------------------------------------------*
*& Deleting via index 
*&---------------------------------------------------------------------*

"Example: The first line in the table is deleted.
DELETE it INDEX 1.

"If USING KEY is not used, INDEX can only be used with index tables.
"If doing so, it determines the line from the primary table index.
"If a secondary key is specified, the secondary table index is respected
"Example: same as above
DELETE it INDEX 1 USING KEY primary_key.

"Deleting an index range; FROM or TO alone can also be specified
DELETE it FROM 2 TO 5.

*&---------------------------------------------------------------------*
*& Deleting via keys
*&---------------------------------------------------------------------*

"The line must have a compatible type to the tables line type and
"include key values. The first found line with the corresponding keys
"is deleted.
"If the key is empty, no line is deleted.
DELETE TABLE it FROM line.

"Instead of specifying the keys using a data object ("line" above),
"the keys can be specified separately. All key values must be specified.
"Example: Respects keys from primary table index.
DELETE TABLE it WITH TABLE KEY a = 1.

"You can also specify secondary keys.
"Example: Same as above
DELETE TABLE it WITH TABLE KEY primary_key COMPONENTS a = 1.

DELETE TABLE it_sec WITH TABLE KEY sec_key COMPONENTS ...

*&---------------------------------------------------------------------*
*& Deleting multiple lines based on a WHERE condition
*&---------------------------------------------------------------------*

"Specifying the additions USING KEY, FROM, TO is also possible.
DELETE it WHERE a < 6.

"Excursion: Deleting in a LIKE-like fashion you may know from
"ABAP SQL statements.
"The LIKE addition is not available for the WHERE clause in DELETE
"statements for internal tables as is the case for ABAP SQL DELETE statements.
DATA(str_table) = VALUE string_table( ( `abcZ` ) ( `Zdef` ) ( `gZhi` ) 
                                      ( `Zjkl` ) ( `Zmno` ) ( `pqrZ` ) ).    

"You can, for example, use logical operators such as CP (conforms to pattern)
"All lines that begin with Z are to be deleted.
DELETE str_table WHERE table_line CP `Z*`.
"Result: abcZ / gZhi / pqrZ

*&---------------------------------------------------------------------*
*& Deleting the current line inside a LOOP statement
*&---------------------------------------------------------------------*

"The following example illustrates deleting the current table line
"using a DELETE statement within a LOOP statement. Lines with even
"numbers are deleted.
"Note:
"- The short form of the DELETE statement always deletes the
"  current first line implicitly. It is only possible within a LOOP
"  statement and the delete operation is performed on the same internal
"  table.
"- The field symbol (or reference variable) should not be used after
"  the DELETE statement any more.
DATA itab1 TYPE TABLE OF i WITH EMPTY KEY.
itab1 = VALUE #( ( 1 ) ( 2 ) ( 3 ) ( 4 ) ( 5 ) ( 6 ) ( 7 ) ( 8 ) ( 9 ) ( 10 ) ).

LOOP AT itab1 ASSIGNING FIELD-SYMBOL(<fs>).
  IF <fs> MOD 2 = 0.
    DELETE itab1.
  ENDIF.
ENDLOOP.

*Table content:
*1
*3
*5
*7
*9

"The following, similar example (uneven numbers are deleted) uses a
"table which is looped over by specifying the addition USING KEY.
"In this case (using LOOP ... USING KEY ...), the short form of the
"DELETE statement cannot be used. Use the DELETE statement with the
"addition USING KEY loop_key to delete the current first line.
"loop_key is a predefined name to be used with DELETE and within
"loops that specify LOOP ... USING KEY .... No other key name is
"possible here.
DATA itab2 TYPE TABLE OF i WITH NON-UNIQUE KEY table_line.
itab2 = VALUE #( ( 1 ) ( 2 ) ( 3 ) ( 4 ) ( 5 ) ( 6 ) ( 7 ) ( 8 ) ( 9 ) ( 10 ) ).

LOOP AT itab2 USING KEY primary_key REFERENCE INTO DATA(dref2).
  IF dref2->* MOD 2 <> 0.
    DELETE itab2 USING KEY loop_key.
  ENDIF.
ENDLOOP.

*Table content:
*2
*4
*6
*8
*10
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Deleting Duplicate Lines

- `DELETE DUPLICATES FROM` statements delete all lines except the first in groups where multiple lines share the same content in specific components.
- These statements operate similarly to `DELETE ADJACENT DUPLICATES FROM` but do not require prior sorting.
- `COMPARING` addition:
  - If not specified, the groups are determined by the content of the key fields of the table key used, which can be referenced implicitly or explicitly using `USING KEY`.
  - You can specify individual fields for comparison (e.g., `COMPARING comp1 comp2`) or use `ALL FIELDS` to compare all contents (`COMPARING ALL FIELDS`).
  - Using the pseudo component `table_line` in `COMPARING table_line` is equivalent to `COMPARING ALL FIELDS`.
- `USING KEY` addition:
  - This explicitly specifies the table key.
  - It affects the order of table lines used to form the groups.
  - Specifying the primary table key explicitly has the same effect as omitting it since the primary table key is used implicitly.
  - Secondary table key specification and line processing:
    - For a sorted key: Lines are processed in ascending order according to the secondary table index.
    - For a hashed key: Lines are processed in the order they were inserted. Prior sorting does not alter the order when using secondary hashed keys.
- If no explicit table key is specified, the primary table key is used implicitly.

> [!NOTE]  
> - Duplicate deletion statements that use the primary table key implicitly should not be used for standard tables whose primary table key is empty. 
> - Using the standard table key as the primary table key may lead to unexpected results. In the case of structured line types, the standard table key can include all character- and byte-like components. Additionally, the standard key of a standard table can be empty.  
> - The system field `sy-subrc` is set to `0` if at least one row has been deleted and is set to `4` if no rows were deleted.

Syntax patterns: 

``` abap
"Implicitly using the primary table key
DELETE DUPLICATES FROM it.

"Deletion respecting the values of the entire line
DELETE DUPLICATES FROM it COMPARING ALL FIELDS.

"Only lines are deleted with matching content in specific fields
DELETE DUPLICATES FROM it COMPARING a c.

"Deletion respecting a specified table key
"Using a secondary table key
DELETE DUPLICATES FROM it USING KEY sec_key.

"Using the primary table key by specifying its default name;
"the example statement corresponds to the first statement above
"as it uses the primary table key implicitly
DELETE DUPLICATES FROM it USING KEY primary_key.

"Combining COMPARING and USING KEY
DELETE DUPLICATES FROM it USING KEY primary_key COMPARING a.
```

To try out the following executable example, create a demo class named `zcl_demo_abap`, or reuse it if it already exists. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. The example is set up to display output in the console. 


```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.


CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.

*&---------------------------------------------------------------------*
*& DELETE DUPLICATES FROM statements
*&---------------------------------------------------------------------*

    "Demo structured type
    TYPES:
      BEGIN OF demo_struc,
        a TYPE i,
        b TYPE c LENGTH 3,
      END OF demo_struc.

    "Demo internal tables with different key definitions
    DATA it_std_pr_key TYPE TABLE OF demo_struc WITH NON-UNIQUE KEY a.
    DATA it_std_sec_key TYPE TABLE OF demo_struc WITH EMPTY KEY
                                                 WITH NON-UNIQUE SORTED KEY sk COMPONENTS a.
    DATA copy_tab TYPE TABLE OF demo_struc WITH EMPTY KEY.

    "Populating internal tables with demo data
    "Note that the duplicates are intentionally scattered.
    copy_tab = VALUE #( ( a = 1 b = 'aaa' )
                        ( a = 3 b = 'ccc' )
                        ( a = 2 b = 'bbb' )
                        ( a = 1 b = 'aaa' )
                        ( a = 4 b = 'eee' )
                        ( a = 1 b = 'ddd' )
                        ( a = 2 b = 'bbb' )
                        ( a = 3 b = 'ccc' )
                        ( a = 2 b = 'aaa' )
                        ( a = 3 b = 'ccc' )
                        ( a = 3 b = 'ddd' ) ).

    it_std_pr_key = copy_tab.
    it_std_sec_key = copy_tab.

*&---------------------------------------------------------------------*
*& DELETE DUPLICATES statements without further addition
*&---------------------------------------------------------------------*

    out->write( `1) No addition (standard table with defined primary table key)` ).

    DELETE DUPLICATES FROM it_std_pr_key.

    DATA(veri_tab) = it_std_pr_key.
    out->write( data = it_std_pr_key name = `it_std_pr_key` ).
    out->write( |\n| ).

*&---------------------------------------------------------------------*
*& COMPARING addition
*&---------------------------------------------------------------------*

    out->write( `2) COMPARING ALL FIELDS` ).

    DELETE DUPLICATES FROM it_std_pr_key COMPARING ALL FIELDS.

    out->write( data = it_std_pr_key name = `it_std_pr_key` ).
    out->write( |\n| ).

    out->write( `3) COMPARING comp ...` ).

    it_std_pr_key = copy_tab.

    DELETE DUPLICATES FROM it_std_pr_key COMPARING b.

    out->write( data = it_std_pr_key name = `it_std_pr_key` ).
    out->write( |\n| ).

*&---------------------------------------------------------------------*
*& USING KEY addition
*&---------------------------------------------------------------------*

    out->write( `4) USING KEY (secondary table key)` ).

    DELETE DUPLICATES FROM it_std_sec_key USING KEY sk.

    out->write( data = it_std_sec_key name = `it_std_sec_key` ).
    out->write( |\n| ).

    out->write( `5) USING KEY (secondary table key; plus COMPARING)` ).

    it_std_sec_key = copy_tab.

    DELETE DUPLICATES FROM it_std_sec_key USING KEY sk COMPARING b.

    out->write( data = it_std_sec_key name = `it_std_sec_key` ).
    out->write( |\n| ).

    out->write( `6) USING KEY (primary table key)` ).

    it_std_pr_key = copy_tab.

    DELETE DUPLICATES FROM it_std_pr_key USING KEY primary_key.

    out->write( data = it_std_pr_key name = `it_std_pr_key` ).
    out->write( |\n| ).
    IF veri_tab = it_std_pr_key.
      out->write( `The compared tables have identical content.` ).
    ELSE.
      out->write( `The compared tables have different content.` ).
    ENDIF.
  ENDMETHOD.
ENDCLASS.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Deleting Adjacent Duplicate Lines

- `DELETE ADJACENT DUPLICATES` statements allow you to remove all adjacent duplicate lines except for the first line in groups with identical content in specific components.  
- Generally, you should sort the data appropriately before using these statements, unlike `DELETE DUPLICATES FROM` statements.  
- Refer to the _Deleting Duplicate Lines_ section for additional information.

Syntax patterns: 

``` abap
"Sorting before using DELETE ADJACENT DUPLICATES FROM
SORT it ...

"Implicitly using the primary table key
DELETE ADJACENT DUPLICATES FROM it.

"Deletion respecting the values of the entire line
DELETE ADJACENT DUPLICATES FROM it COMPARING ALL FIELDS.

"Only lines are deleted with matching content in specific fields
DELETE ADJACENT DUPLICATES FROM it COMPARING a c.

"Deletion respecting a specified table key
"Using a secondary table key
DELETE ADJACENT DUPLICATES FROM it USING KEY sec_key.

"Using the primary table key by specifying its default name;
"the example statement corresponds to the first statement above
"as it uses the primary table key implicitly
DELETE ADJACENT DUPLICATES FROM it USING KEY primary_key.

"Combining COMPARING and USING KEY
DELETE ADJACENT DUPLICATES FROM it USING KEY primary_key COMPARING a.
```
 
To try out the following executable example, create a demo class named `zcl_demo_abap`, or reuse it if it already exists. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. The example is set up to display output in the console. 

```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.


CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.

*&---------------------------------------------------------------------*
*& DELETE ADJACENT DUPLICATES statements
*&
*& Note: As the statements usually require a suitable sorting, the demo
*&       DELETE ADJACENT DUPLICATES statements are preceded by SORT
*&       statements.
*&---------------------------------------------------------------------*

    "Demo structured type
    TYPES:
      BEGIN OF demo_struc,
        a TYPE i,
        b TYPE c LENGTH 3,
      END OF demo_struc.

    "Demo internal tables with different key definitions
    DATA it_std_pr_key TYPE TABLE OF demo_struc WITH NON-UNIQUE KEY a.
    DATA it_std_sec_key TYPE TABLE OF demo_struc WITH EMPTY KEY
                                                 WITH NON-UNIQUE SORTED KEY sk COMPONENTS a.
    DATA copy_tab TYPE TABLE OF demo_struc WITH EMPTY KEY.

    "Populating internal tables with demo data
    "Note that the duplicates are intentionally scattered.
    copy_tab = VALUE #( ( a = 1 b = 'aaa' )
                        ( a = 3 b = 'ccc' )
                        ( a = 2 b = 'bbb' )
                        ( a = 1 b = 'aaa' )
                        ( a = 4 b = 'eee' )
                        ( a = 1 b = 'ddd' )
                        ( a = 2 b = 'bbb' )
                        ( a = 3 b = 'ccc' )
                        ( a = 2 b = 'aaa' )
                        ( a = 3 b = 'ccc' )
                        ( a = 3 b = 'ddd' ) ).

    it_std_pr_key = copy_tab.
    it_std_sec_key = copy_tab.

*&---------------------------------------------------------------------*
*& DELETE ADJACENT DUPLICATES statements without further addition
*&---------------------------------------------------------------------*

    out->write( `1) No addition (standard table with defined primary table key)` ).
    SORT it_std_pr_key.

    out->write( data = it_std_pr_key name = `it_std_pr_key after sorting` ).
    out->write( |\n| ).

    DELETE ADJACENT DUPLICATES FROM it_std_pr_key.

    DATA(veri_tab) = it_std_pr_key.
    out->write( data = it_std_pr_key name = `it_std_pr_key after deleting` ).
    out->write( |\n| ).

*&---------------------------------------------------------------------*
*& COMPARING addition
*&---------------------------------------------------------------------*

    out->write( `2) COMPARING ALL FIELDS` ).

    it_std_pr_key = copy_tab.
    SORT it_std_pr_key BY table_line.
    out->write( data = it_std_pr_key name = `it_std_pr_key after sorting` ).
    out->write( |\n| ).

    DELETE ADJACENT DUPLICATES FROM it_std_pr_key COMPARING ALL FIELDS.

    out->write( data = it_std_pr_key name = `it_std_pr_key after deleting` ).
    out->write( |\n| ).

    out->write( `4) COMPARING comp ...` ).

    it_std_pr_key = copy_tab.
    SORT it_std_pr_key BY b.
    out->write( data = it_std_pr_key name = `it_std_pr_key after sorting` ).
    out->write( |\n| ).

    DELETE ADJACENT DUPLICATES FROM it_std_pr_key COMPARING b.

    out->write( data = it_std_pr_key name = `it_std_pr_key after deleting` ).
    out->write( |\n| ).

*&---------------------------------------------------------------------*
*& USING KEY addition
*&---------------------------------------------------------------------*

    out->write( `5) USING KEY (secondary table key)` ).

    SORT it_std_sec_key BY a.
    out->write( data = it_std_sec_key name = `it_std_sec_key after sorting` ).
    out->write( |\n| ).

    DELETE ADJACENT DUPLICATES FROM it_std_sec_key USING KEY sk.

    out->write( data = it_std_sec_key name = `it_std_sec_key after deleting` ).
    out->write( |\n| ).

    out->write( `6) USING KEY (secondary table key; plus COMPARING)` ).

    it_std_sec_key = copy_tab.
    SORT it_std_sec_key BY b.
    out->write( data = it_std_sec_key name = `it_std_sec_key after sorting` ).
    out->write( |\n| ).

    DELETE ADJACENT DUPLICATES FROM it_std_sec_key USING KEY sk COMPARING b.

    out->write( data = it_std_sec_key name = `it_std_sec_key after deleting` ).
    out->write( |\n| ).

    out->write( `7) USING KEY (primary table key)` ).

    it_std_pr_key = copy_tab.
    SORT it_std_pr_key BY a.
    out->write( data = it_std_pr_key name = `it_std_pr_key after sorting` ).
    out->write( |\n| ).

    DELETE ADJACENT DUPLICATES FROM it_std_pr_key USING KEY primary_key.

    out->write( data = it_std_pr_key name = `it_std_pr_key after deleting` ).
    out->write( |\n| ).
    IF veri_tab = it_std_pr_key.
      out->write( `The compared tables have identical content.` ).
    ELSE.
      out->write( `The compared tables have different content.` ).
    ENDIF.
  ENDMETHOD.
ENDCLASS.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Deleting the Entire Internal Table Content

The 
[`CLEAR`](https://help.sap.com/docs/abap-cloud/abap-keyword/clear)
and
[`FREE`](https://help.sap.com/docs/abap-cloud/abap-keyword/free)
statements allow you to delete the entire table content.

The difference between the two is in the handling of the memory space originally allocated to the table. When a table is cleared with `CLEAR`,
the content is removed, but the memory space initially requested remains
allocated. If the table is populated again later, the memory space is still
available, which is a performance advantage over 
clearing an internal table with `FREE`. Such a statement also
deletes the table content, but it also releases the memory
space. 
Note that an assignment using the `VALUE` operator without entries in the parentheses clears the internal table. 

``` abap
CLEAR it.

"This statement additionally releases memory space.
FREE it.

"Assignment using the VALUE operator without entries in the parentheses
it = VALUE #( ). 

"The same applies to data reference variables pointing to internal tables.
it_ref = NEW #( ).
```
<p align="right"><a href="#top">⬆️ back to top</a></p>

## Sorting Internal Tables

-   Sorted tables are stored in the memory in an automatically sorted
    order, hence, they cannot be sorted explicitly with
    [`SORT`](https://help.sap.com/docs/abap-cloud/abap-keyword/sort-itab).
-   For standard and hashed tables, the order can be changed.
-   When using `SORT` statements, the sort order is derived either
    by the primary table key (Note: Secondary keys
    cannot be used for the sorting.) or by explicitly specifying the
    fields to be sorted by.
-   Explicit specification is the recommended way because it is
    easier to understand and can prevent unwanted sorting results,
    especially with tables with standard key.
- Note that sorting is unstable by default concerning preserving the order of table lines with identical sort keys. Sorting results can vary if the table is sorted multiple times.
- You can also sort dynamically. For more information, refer to the [Dynamic Programming](06_Dynamic_Programming.md) cheat sheet.


<table>
<tr>
<td> Subject </td> <td> Details/Code Snippet </td>
</tr>
<tr>
<td> Sorting by primary table key </td>
<td>

``` abap
"Implicit sorting by primary table key and in ascending order by default
SORT itab.

"Optional additions to determine the sort order
"As mentioned above, ASCENDING is used implicitly. Here, specifying it explicitly.
SORT itab ASCENDING.
SORT itab DESCENDING.
```

The effect of sorting can have an unexpected result if you use the simple form of the statement and do not explicitly specify the keys. If an internal table has a structured line type and (perhaps inadvertently) the standard key as the primary table key, that is, all character-like and byte-like components make up the primary table key, all these components are taken into account when the table is sorted.
``` abap
"Is basically the same as it2
DATA it1 TYPE TABLE OF zdemo_abap_fli.

DATA it2 TYPE STANDARD TABLE OF zdemo_abap_fli WITH DEFAULT KEY.

"Respecting the standard key when sorting
SORT it1.
```
Plus: Suppose there are only elementary numeric components in an internal table with a structured line type. In this case, sorting has no effect because the primary table key is considered empty. This is also applies to tables declared with `EMPTY KEY`.

</td>
</tr>

<tr>
<td> Sorting by explicitly specifying components </td>
<td>

You can sort by any component of the internal table. It is also possible to specify the sort order 
(even component-wise). Explicitly specifying the components has the advantage that your code is easier to understand and you can avoid unexpected results if you accidentally use `SORT` without the `BY` addition on empty and standard table keys.

<br>

``` abap
DATA it3 TYPE TABLE OF struc WITH NON-UNIQUE KEY a.

"Sorting by primary table key a
SORT itab.

"Specifying the component to sort for; here, it is the same as the key;
"this way, the sorting is easier to understand
SORT itab BY a.

"Syntax showing multiple component sorting with component-wise sort order
SORT itab BY a b ASCENDING c DESCENDING.

"Sorting respecting the entire line (e. g. in the context of tables with
"empty or standard keys)
SORT itab BY table_line.
```

</td>
</tr>

<tr>
<td> Stable sorting </td>
<td>

By default, the sorting is unstable concerning preserving the order of table lines with identical sort keys. To ensure a stable sorting with preserving the order of table lines with identical 
sort keys, you can use the `STABLE` addition.<br><br>
This code example explores the difference in sorting results when using `STABLE` versus not using it with the `SORT` statement. A `SELECT` statement retrieves data from an internal table, specifying an `ORDER BY` clause for two columns. `SORT` statements sort the internal table. Using `STABLE` demonstrates that the relative order of the columns specified in the `ORDER BY` clause is preserved. Without `STABLE`, this relative order is not necessarily maintained. The `CL_ABAP_DIFF` class is used to compare the internal table content.

<br>

``` abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.


CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.
    TYPES: BEGIN OF demo_flights,
             carrid   TYPE c LENGTH 3,
             connid   TYPE n LENGTH 4,
             cityfrom TYPE c LENGTH 20,
             cityto   TYPE c LENGTH 20,
           END OF demo_flights,
           ty_flights TYPE TABLE OF demo_flights WITH EMPTY KEY.

    DATA(itab) = VALUE ty_flights(
      ( carrid = 'AA' connid = '0017' cityfrom = 'NEW YORK' cityto = 'SAN FRANCISCO' )
      ( carrid = 'AA' connid = '0064' cityfrom = 'SAN FRANCISCO' cityto = 'NEW YORK' )
      ( carrid = 'AZ' connid = '0555' cityfrom = 'ROME' cityto = 'FRANKFURT' )
      ( carrid = 'AZ' connid = '0788' cityfrom = 'ROME' cityto = 'TOKYO' )
      ( carrid = 'AZ' connid = '0789' cityfrom = 'TOKYO' cityto = 'ROME' )
      ( carrid = 'AZ' connid = '0790' cityfrom = 'ROME' cityto = 'OSAKA' )
      ( carrid = 'DL' connid = '0106' cityfrom = 'NEW YORK' cityto = 'FRANKFURT' )
      ( carrid = 'DL' connid = '1699' cityfrom = 'NEW YORK' cityto = 'SAN FRANCISCO' )
      ( carrid = 'DL' connid = '1984' cityfrom = 'SAN FRANCISCO' cityto = 'NEW YORK' )
      ( carrid = 'JL' connid = '0407' cityfrom = 'TOKYO' cityto = 'FRANKFURT' )
      ( carrid = 'JL' connid = '0408' cityfrom = 'FRANKFURT' cityto = 'TOKYO' )
      ( carrid = 'LH' connid = '0400' cityfrom = 'FRANKFURT' cityto = 'NEW YORK' )
      ( carrid = 'LH' connid = '0401' cityfrom = 'NEW YORK' cityto = 'FRANKFURT' )
      ( carrid = 'LH' connid = '0402' cityfrom = 'FRANKFURT' cityto = 'NEW YORK' )
      ( carrid = 'LH' connid = '2402' cityfrom = 'FRANKFURT' cityto = 'BERLIN' )
      ( carrid = 'LH' connid = '2407' cityfrom = 'BERLIN' cityto = 'FRANKFURT' )
      ( carrid = 'QF' connid = '0005' cityfrom = 'SINGAPORE' cityto = 'FRANKFURT' )
      ( carrid = 'QF' connid = '0006' cityfrom = 'FRANKFURT' cityto = 'SINGAPORE' )
      ( carrid = 'SQ' connid = '0988' cityfrom = 'SINGAPORE' cityto = 'TOKYO' )
      ( carrid = 'UA' connid = '0941' cityfrom = 'FRANKFURT' cityto = 'SAN FRANCISCO' )
      ( carrid = 'UA' connid = '3504' cityfrom = 'SAN FRANCISCO' cityto = 'FRANKFURT' )
      ( carrid = 'UA' connid = '3516' cityfrom = 'NEW YORK' cityto = 'FRANKFURT' )
      ( carrid = 'UA' connid = '3517' cityfrom = 'FRANKFURT' cityto = 'NEW YORK' ) ).

    SELECT carrid, connid, cityfrom, cityto
           FROM @itab AS tab
           ORDER BY carrid, connid
           INTO TABLE @DATA(flights).

    DATA(fl_stable) = flights.
    DATA(fl_non_stable) = flights.

    SORT fl_stable STABLE BY cityfrom cityto.
    SORT fl_non_stable BY cityfrom cityto.

    DATA is_identical TYPE abap_boolean.
    DATA(comparison) = cl_abap_diff=>create( ).
    TRY.
        DATA(comp_result) = comparison->diff( EXPORTING target = fl_stable
                                                        source = fl_non_stable
                                              IMPORTING flag_identical = is_identical ).
        IF is_identical = abap_true.
          out->write( `Comparison result: Identical` ).
        ELSE.
          out->write( `Comparison result: Not identical` ).
        ENDIF.
      CATCH cx_abap_diff INTO DATA(error).
        out->write( error->get_text( ) ).
    ENDTRY.
    out->write( comp_result ).
  ENDMETHOD.
ENDCLASS.
```

</td>
</tr>

</table>

<p align="right"><a href="#top">⬆️ back to top</a></p>


## Grouping Internal Tables

To group internal tables, there are additions for `LOOP AT` statements.

`LOOP AT ... GROUP BY` 
- Groups the lines of internal tables based on a group key. Each group key represents a group, and the lines read are members of that group. 
- Performs a loop across these groups. 
- You can execute a nested loop across the members of each group using `LOOP AT GROUP` statements.
- The statements offer a variety of syntax options, such as the following. For more information, refer to the ABAP Keyword Documentation:

  - `ASCENDING`/`DESCENDING` additions to specify the sort order in the group loop. You can also sort beforehand with `SORT` statements. 
  - `WITHOUT MEMBERS`: This creates groups (requiring group key binding) without assigning actual component values. Access to group lines is not possible. Use this when access is not necessary and you want to enhance read performance. 
  - Specifying the group key after `GROUP BY` 
    - This can be a single data object or multiple keys within parentheses, which define a structure with specific components. 
    - In simple cases, component values of the table line can be assigned to the group key or the components of the group key. However, expressions are also possible on the right side of the group key assignments. 
    - Storing group-specific information in structured group keys.     
      - `GROUP SIZE` to count group members, e.g., `gs = GROUP SIZE`. 
      - `GROUP INDEX` to index group members, e.g., `gi = GROUP INDEX`. 
      - You can choose component names (such as `gs` and `gi` in the previous example) freely. 
      - To use these components, you need a group key binding. 
  - Group key binding 
    - Can be specified at the end of the statement using `INTO` and a data object. You can also use data references (`REFERENCE INTO`) or field symbols (`ASSIGNING ...`). 
    - If specified, the current key's group key is assigned to the specified data object (data reference, or field symbol). You can then address the group in nested loops with `LOOP AT GROUP`. 
    - Note: You can access the read result (e.g., `dobj` in `LOOP AT itab INTO dobj`), but the component values are initial when the group key binding is specified. You can address the group and its component values in nested loops with `LOOP AT GROUP`. 
    - If you do not specify the group key binding, it defaults to a representative binding. In each loop pass, the first line of the current group is assigned to the target area. You can process this *representative* further in nested loops with `LOOP AT GROUP`. With representative binding, the `sy-tabix` value is set as if the loop was specified without grouping.

`LOOP AT GROUP`: 
- Allows for a nested loop across group members. 
- Only applicable with `LOOP ... GROUP BY` statements (provided `WITHOUT MEMBERS` is not specified) 
- After using `LOOP AT GROUP`, you can specify ... 
  - the read result that serves as a representative in representative binding: `LOOP AT it INTO DATA(wa) GROUP BY ... LOOP AT GROUP wa ...`. 
  - the group key binding: `LOOP AT it INTO DATA(wa) GROUP BY ... INTO DATA(gkb). ... LOOP AT GROUP gkb ...`. 
- Additional syntax options like a `WHERE` condition and further grouping are also available.

More information:
- [ABAP Keyword Documentation](https://help.sap.com/docs/abap-cloud/abap-keyword/loop-at-itab-group-by)   
- Iteration expressions can also handle table grouping (`FOR ... IN GROUP`). For example, see the [Constructor Expressions](05_Constructor_Expressions.md) cheat sheet.
- [Internal Tables: Grouping](11_Internal_Tables_Grouping.md) cheat sheet 

The example class below demonstrates internal table grouping options. To try the example out, create a demo class named `zcl_demo_abap`. If it already exists, reuse it. Otherwise, create a new class with a different name. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. The example is designed to display results in the console.

```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.
    TYPES: BEGIN OF demo_struct,
             comp1 TYPE c LENGTH 1,
             comp2 TYPE i,
             comp3 TYPE abap_boolean,
             comp4 TYPE string,
           END OF demo_struct,
           tab_type TYPE TABLE OF demo_struct WITH EMPTY KEY.
    DATA str_table TYPE string_table.

    "Populating a demo internal table as the basis of the syntax example
    "Note: The example loops only use data objects as targets, not data references
    "or field symbols.
    DATA(it) = VALUE tab_type( ( comp1 = 'd' comp2 = 0 comp3 = abap_false )
                               ( comp1 = 'a' comp2 = 1 comp3 = abap_true )
                               ( comp1 = 'a' comp2 = 2 comp3 = abap_false )
                               ( comp1 = 'e' comp2 = 11 comp3 = abap_true )
                               ( comp1 = 'b' comp2 = 5 comp3 = abap_true )
                               ( comp1 = 'b' comp2 = 6 comp3 = abap_false )
                               ( comp1 = 'a' comp2 = 3 comp3 = abap_false )
                               ( comp1 = 'b' comp2 = 4 comp3 = abap_true )
                               ( comp1 = 'c' comp2 = 10 comp3 = abap_true )
                               ( comp1 = 'e' comp2 = 1 comp3 = abap_false )
                               ( comp1 = 'd' comp2 = 7 comp3 = abap_true )
                               ( comp1 = 'a' comp2 = 4 comp3 = abap_true )
                               ( comp1 = 'e' comp2 = 111 comp3 = abap_true ) ).

    "The following example (and several others below) does not specify a nested loop.
    "It does not specify a group key binding either. This means that the work area
    "contains the first line of each group, representing the group in the loop
    "(representative binding). The comp4 component is assigned the sy-tabix value,
    "which is the number of the line in the table without the grouping.
    DATA ita LIKE it.
    LOOP AT it INTO DATA(waa) GROUP BY waa-comp1.
      waa-comp4 = sy-tabix.
      APPEND waa TO ita.
    ENDLOOP.
    out->write( data = ita name = `ita` ).

    "Specifying sort order
    DATA itb LIKE it.
    LOOP AT it INTO DATA(wab) GROUP BY wab-comp1 ASCENDING.
      wab-comp4 = sy-tabix.
      APPEND wab TO itb.
    ENDLOOP.
    out->write( data = itb name = `itb` ).

    "WITHOUT MEMBERS addition; a group key binding is required
    "after WITHOUT MEMBERS
    "The group key binding is added to a string table for visualizing its
    "content.
    "Note: The component values are initial when the group key binding is
    "specified.
    LOOP AT it INTO DATA(wac) GROUP BY wac-comp1 WITHOUT MEMBERS INTO DATA(keyc).
      ASSERT wac IS INITIAL.
      APPEND keyc TO str_table.
    ENDLOOP.
    out->write( data = str_table name = `str_table` ).

    "Using a structured group key
    "The following example just assigns component values to the group key. In this case,
    "the grouping is performed with more than just one criterion as in the previous examples.
    "As a result, table lines are added to the other table in descending order based on the
    "two component values.
    DATA itd LIKE it.
    LOOP AT it INTO DATA(wad) GROUP BY ( key1 = wad-comp1 key2 = wad-comp2 ) DESCENDING.
      APPEND wad TO itd.
    ENDLOOP.
    out->write( data = itd name = `itd` ).

    "In the following example, the group is sorted in ascending order. Note that the
    "group index value uses the original position in the group index. The group key
    "binding information is added to a string table for visualizing its content.
    CLEAR str_table.
    LOOP AT it INTO DATA(wae) GROUP BY ( key = wae-comp1 gi = GROUP INDEX gs = GROUP SIZE ) ASCENDING INTO DATA(keye).      
      APPEND |Key component: '{ keye-key }', group index: '{ keye-gi }', group size: '{ keye-gs }'| TO str_table.
    ENDLOOP.
    out->write( data = str_table name = `str_table` ).

    "LOOP AT GROUP: Nested loop across group members
    "Unlike the previous example, the example uses a nested loop across the groups (the group key binding is
    "specified after LOOP AT GROUP). There, the component values of the members can be accessed.
    DATA itf LIKE it.
    LOOP AT it INTO DATA(waf) GROUP BY ( key = waf-comp1 gi = GROUP INDEX gs = GROUP SIZE ) ASCENDING INTO DATA(keyf).      
      LOOP AT GROUP keyf INTO DATA(memberf).
        APPEND VALUE #( comp1 = memberf-comp1 comp2 = memberf-comp2 comp3 = memberf-comp3
        comp4 = |Key component: '{ keyf-key }', group index: '{ keyf-gi }', group size: '{ keyf-gs }'|
        ) TO itf.
      ENDLOOP.
    ENDLOOP.
    out->write( data = itf name = `itf` ).

    "The objective of this example is to extract the line with the highest value in a particular
    "column within a group from the original table to another.
    "The example uses representative binding, i.e. the representative of the group is specified
    "in the work area, not in a group key binding.
    DATA itg LIKE it.
    LOOP AT it INTO DATA(wag) GROUP BY wag-comp1 ASCENDING.
      LOOP AT GROUP wag INTO DATA(memberg) GROUP BY memberg-comp2 DESCENDING.
        APPEND memberg TO itg.
        EXIT.
      ENDLOOP.
    ENDLOOP.
    out->write( data = itg name = `itg` ).

    "The following example is similar to the previous example, and yields the same result.
    "Here, the group key binding is specified after LOOP AT GROUP.
    DATA ith LIKE it.
    LOOP AT it INTO DATA(wah) GROUP BY wah-comp1 ASCENDING.
      LOOP AT GROUP wah INTO DATA(memberh) GROUP BY memberh-comp2 DESCENDING.
        APPEND memberh TO ith.
        EXIT.
      ENDLOOP.
    ENDLOOP.
    ASSERT itg = ith.
    out->write( data = ith name = `ith` ).

    "Additional syntax options, like specifying a WHERE condition in both nested and outer
    "loops, are possible. The example below shows that the LOOP AT GROUP statement assigns
    "the value of sy-tabix to the value that would be set for the current line in the LOOP
    "without grouping.
    DATA iti LIKE it.
    LOOP AT it INTO DATA(wai) GROUP BY wai-comp1 ASCENDING.
      LOOP AT GROUP wai INTO DATA(memberi) WHERE comp3 = abap_true.
        APPEND VALUE #( comp1 = memberi-comp1 comp2 = memberi-comp2 comp3 = memberi-comp3
        comp4 = |sy-tabix: '{ sy-tabix }'|
        ) TO iti.
      ENDLOOP.
    ENDLOOP.
    out->write( data = iti name = `iti` ).
  ENDMETHOD.

ENDCLASS.
```

The following example compares a `LOOP AT` statement with a `FOR` loop in a constructor expression. The goal is to highlight their syntactical similarities and differences, such as the greater flexibility of `LOOP AT` statements in terms of additional specifications within the loop and the common use of `FOR` loops to create an internal table.


```abap
SELECT *
    FROM zdemo_abap_flsch
    INTO TABLE @DATA(fl_tab).

DATA memb LIKE fl_tab.
TYPES tab_type LIKE memb.
DATA member_tab TYPE TABLE OF tab_type WITH EMPTY KEY.
DATA tab TYPE string_table.

"-------------------------- LOOP AT statement --------------------------
LOOP AT fl_tab INTO DATA(flight)
    GROUP BY ( carrier = flight-carrid cityfr = flight-cityfrom
                size = GROUP SIZE index = GROUP INDEX )
                ASCENDING REFERENCE INTO DATA(group_ref).

    APPEND |carrier = "{ group_ref->carrier }", cityfr = "{ group_ref->cityfr }", size = "{ group_ref->size }", index = "{ group_ref->index }" | TO tab.

    CLEAR memb.
    LOOP AT GROUP group_ref ASSIGNING FIELD-SYMBOL(<flight>).
    memb = VALUE #( BASE memb ( <flight> ) ).
    ENDLOOP.

    APPEND memb TO member_tab.
ENDLOOP.

"-------------------------- FOR loop --------------------------
TYPES: BEGIN OF demo_struc,
            member LIKE memb,
            info   TYPE string,
        END OF demo_struc.

TYPES ty_itab_constr TYPE TABLE OF demo_struc WITH EMPTY KEY.

DATA(itab_constr) = VALUE ty_itab_constr( FOR GROUPS g OF fl IN fl_tab
        GROUP BY ( c = fl-carrid cifr = fl-cityfrom
                    size = GROUP SIZE index = GROUP INDEX ) ASCENDING
        LET m = VALUE tab_type( FOR <fl> IN GROUP g ( <fl> ) ) IN
        ( member = m info = |carrid = "{ g-c }", cityfrom = "{ g-cifr }", size = "{ g-size }", index = "{ g-index }" | ) ).
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

## Collecting Values

- You can use `COLLECT` statements, for example, to add the values of numeric components to the corresponding values in an internal table. 
- It is recommended that you use it mainly for internal tables with a unique primary key, especially hashed tables.
- Find more information [here](https://help.sap.com/docs/abap-cloud/abap-keyword/collect)

``` abap
"This example demonstrates how to insert data from a database table
"into an internal table in a compressed way. Within a SELECT loop,
"a COLLECT statement is used to consolidate lines with identical
"primary key components (carrid and connid) by summing the number
"of occupied seats in the numeric component (seatsocc).
"Additionally, an internal table is filled by adding all read lines.
"This table is looped across to simulate the effect of the COLLECT
"statement.

DATA: BEGIN OF seats,
        carrid   TYPE zdemo_abap_fli-carrid,
        connid   TYPE zdemo_abap_fli-connid,
        seatsocc TYPE zdemo_abap_fli-seatsocc,
        END OF seats,
        seats_tab_col LIKE HASHED TABLE OF seats WITH UNIQUE KEY carrid connid,
        seats_tab_all LIKE TABLE OF seats WITH EMPTY KEY,
        seats_tab_loop_grp LIKE seats_tab_col.

SELECT carrid, connid, seatsocc
        FROM zdemo_abap_fli
        INTO @seats.
    COLLECT seats INTO seats_tab_col.
    APPEND seats TO seats_tab_all.
ENDSELECT.

LOOP AT seats_tab_all INTO DATA(wa) GROUP BY ( key1 = wa-carrid key2 = wa-connid ).
    INSERT VALUE #( carrid = wa-carrid connid = wa-connid ) INTO TABLE seats_tab_loop_grp ASSIGNING FIELD-SYMBOL(<fs>).
    LOOP AT GROUP wa INTO DATA(member).
    <fs>-seatsocc = <fs>-seatsocc + member-seatsocc.
    ENDLOOP.
ENDLOOP.

ASSERT seats_tab_loop_grp = seats_tab_col.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

## Getting Information about Internal Tables, Table Lines, Table Types

### Checking the Existence of a Line in an Internal Table

This is relevant if you are not interested in the content of a table
line, but only want to find out whether a line exists that matches to the
index or key specifications. To do this, use a [`READ TABLE`](https://help.sap.com/docs/abap-cloud/abap-keyword/read-table-itab)
statement with the `TRANSPORTING NO FIELDS` addition. The
addition indicates that no actual content is to be read. If the search was
successful and an entry exists, the system field `sy-subrc` is
set to 0.

A newer way to check the existence of a line is the [predicate
function](https://help.sap.com/docs/abap-cloud/abap-keyword/predicate-function)
[`line_exists( )`](https://help.sap.com/docs/abap-cloud/abap-keyword/rel-exp-line-exists).
This function expects a [table
expression](https://help.sap.com/docs/abap-cloud/abap-keyword/table-expression) as an argument.
See below for more on table expressions. Note that table expressions do not set system fields.
``` abap
"Read using a key
READ TABLE it WITH KEY b = 2 TRANSPORTING NO FIELDS.

IF sy-subrc = 0.
  ...
ENDIF.

"Read using the index
READ TABLE it INDEX 1 TRANSPORTING NO FIELDS.

IF sy-subrc = 0.
  ...
ENDIF.

"Read using the key
IF line_exists( it[ b = 2 ] ).
  ...
ENDIF.

"Read using the index
IF line_exists( it[ 1 ] ).
  ...
ENDIF.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Checking the Index of a Line in an Internal Table

If you want to find out about the index of a line in an internal table, you can also make use of the `READ TABLE` statement above. If
the line is found, the system field `sy-tabix` is set to the number of the index. Otherwise, the built-in function
[`line_index( )`](https://help.sap.com/docs/abap-cloud/abap-keyword/itab-func-line-index) can be used. It returns the index of the found line or 0 if the line does not exist.

``` abap
DATA(itab) = VALUE string_table( ( `aaa` ) ( `bbb` ) ).
READ TABLE itab WITH KEY table_line = `bbb` TRANSPORTING NO FIELDS.
"2
DATA(tabix) = sy-tabix.

"1
DATA(idx) = line_index( itab[ table_line = `aaa` ] ).

"Note: No primary table index with hashed tables
DATA(hashed_tab) = VALUE string_hashed_table( ( `a` ) ( `b` ) ( `c` ) ).
"-1
DATA(hashed_primary_idx) = line_index( hashed_tab[ table_line = `c` ] ).

"Index access in hashed tables only using a secondary table index
TYPES: BEGIN OF s,
          comp1 TYPE i,
          comp2 TYPE i,
        END OF s,
        ttype TYPE HASHED TABLE OF s WITH UNIQUE KEY comp1 WITH NON-UNIQUE SORTED KEY sk COMPONENTS comp2.

DATA(hashed_tab2) = VALUE ttype( ( comp1 = 1 comp2 = 10 )
                                 ( comp1 = 2 comp2 = 8 )
                                 ( comp1 = 3 comp2 = 9 ) ).

"3
DATA(hashed_secondary_idx) = line_index( hashed_tab2[ KEY sk comp2 = 10 ] ).
"1
hashed_secondary_idx = line_index( hashed_tab2[ KEY sk comp2 = 8 ] ).
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Checking How Many Lines Exist in an Internal Table

`lines( )` is another built-in function that you can use to check how many lines exist in an internal table. It returns an integer value.

``` abap
DATA(itab) = VALUE string_table( ( `a` ) ( `b` ) ( `c` ) ( `d` ) ( `e` ) ).

"5
DATA(number_of_lines) = lines( itab ).

"Excursion: Finding out the number of lines in a table by specifying concrete
"component values, e.g. you want to find out how many lines exist in the table 
"that have the value 1 for comp2
TYPES: BEGIN OF struct,
          comp1 TYPE c LENGTH 3,
          comp2 TYPE i,
        END OF struct,
        tab_type TYPE TABLE OF struct WITH EMPTY KEY.

DATA(it) = VALUE tab_type( ( comp1 = 'a' comp2 = 1  )
                           ( comp1 = 'b' comp2 = 1  )
                           ( comp1 = 'c' comp2 = 1  )
                           ( comp1 = 'd' comp2 = 2  )
                           ( comp1 = 'e' comp2 = 3  )
                           ( comp1 = 'f' comp2 = 4  )
                           ( comp1 = 'g' comp2 = 5  ) ).

"7
DATA(line_num) = lines( it ).

"Finding out the number of lines in a table by component value, e.g.
"using constructor expressions and specifying a WHERE clause.
"The example creates an new internal table inline using VALUE and a FOR loop,
"specified with a WHERE clause. The lines function is applied to the
"table created inline.
"3
DATA(line_num_filtered1) = lines( VALUE tab_type( FOR wa IN it WHERE ( comp2 = 1 ) ( wa ) ) ).

"Using the REDUCE operator
"The example adds 1 to the resulting integer if the comp2 value of the iterated line is greater than 1.
"The lines function is not relevant in the example.
"4
DATA(line_num_filtered2) = REDUCE i( INIT var = 0
                                     FOR <line> IN it
                                     WHERE ( comp2 > 1 )
                                     NEXT var += 1 ).

"Using the FILTER operator
"Note: The source table must have at least one sorted key or a hash key for accessing.
"If the table does not have such a primary table key, a secondary table key must be available.
TYPES: tab_type_sorted TYPE TABLE OF struct with NON-UNIQUE SORTED KEY sec_key COMPONENTS comp2.
DATA it_sorted type tab_type_sorted.
it_sorted = it.

"The example creates an new internal table inline using FILTER,
"specified with a WHERE clause. The lines function is applied to the
"table created inline.
"3
DATA(line_num_filtered3) = lines( FILTER #( it_sorted USING KEY sec_key WHERE comp2 = 1 ) ).
"4
DATA(line_num_filtered4) = lines( FILTER #( it_sorted USING KEY sec_key WHERE comp2 > 1 ) ).

"Using LOOP statements
CLEAR number_of_lines.
"No WHERE condition as all lines shall be processed
"7
LOOP AT it REFERENCE INTO DATA(line).
  number_of_lines += 1.
ENDLOOP.

CLEAR number_of_lines.
"3
LOOP AT it transporting no fields where comp2 = 1.
  number_of_lines += 1.
ENDLOOP.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Getting Table (Type) Information at Runtime

Using [Runtime Type Identification (RTTI)](https://help.sap.com/docs/abap-cloud/abap-keyword/runtime-type-identification),
you can get type information on internal tables and table types at runtime. 

For more information, see the [Dynamic Programming](06_Dynamic_Programming.md) ABAP cheat sheet.

RTTI example: 
```abap
TYPES tab_type TYPE SORTED TABLE OF zdemo_abap_flsch
       WITH UNIQUE KEY carrid connid
       WITH NON-UNIQUE SORTED KEY sec_key ALIAS sk COMPONENTS countryfr cityto.
DATA itab TYPE tab_type.

DATA(tdo_d) = cl_abap_typedescr=>describe_by_data( itab ).
"DATA(tdo_d) = cl_abap_typedescr=>describe_by_name( 'TAB_TYPE' ).

"Cast to get more specific information
DATA(tdo_itab) = CAST cl_abap_tabledescr( cl_abap_typedescr=>describe_by_data( itab ) ).
"DATA(tdo_itab) = CAST cl_abap_tabledescr( tdo_d ).

DATA(type_category_itab) = tdo_itab->kind.
DATA(relative_name_itab) = tdo_itab->get_relative_name( ).
... "Explore more options by positioning the cursor behind -> and choosing CTRL + Space
DATA(table_kind_itab) = tdo_itab->table_kind.
DATA(table_keys_itab) = tdo_itab->key.
DATA(table_keys_more_details_itab) = tdo_itab->get_keys( ).
DATA(table_has_unique_key_itab) = tdo_itab->has_unique_key.
DATA(table_key_alias_itab) = tdo_itab->get_key_aliases( ).
DATA(line_type_itab) = tdo_itab->get_table_line_type( ).
DATA(table_component_info_itab) = CAST cl_abap_structdescr( tdo_itab->get_table_line_type( ) ).
DATA(table_components_itab) = CAST cl_abap_structdescr( tdo_itab->get_table_line_type( ) )->components.
DATA(table_comps_more_info_itab) = CAST cl_abap_structdescr( tdo_itab->get_table_line_type( ) )->get_components( ).
DATA(applies_to_data_itab) = tdo_itab->applies_to_data( VALUE tab_type( ) ).
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

## Operations with Internal Tables Using ABAP SQL SELECT Statements

### Internal Tables as Target Data Objects in SELECT Queries

Adding multiple lines from a database table to an internal table using
[`SELECT`](https://help.sap.com/docs/abap-cloud/abap-keyword/select),
for example, based on a condition. In the case below, the internal table
is created inline. 
``` abap
SELECT FROM dbtab
  FIELDS comp1, comp2 ...
  WHERE ...
  INTO TABLE @DATA(itab_sel).
```

Adding multiple lines from a database table using `SELECT`, for example, based on a condition when the database table has a line type that is incompatible with the internal table. The `*` character means that all fields are selected. The other examples define specific fields.
The `APPENDING CORRESPONDING FIELDS INTO TABLE` addition appends the selected data to the end of the table without deleting existing
table entries. The `INTO CORRESPONDING FIELDS OF TABLE` addition adds lines and deletes existing table entries.
``` abap
SELECT FROM dbtab2
  FIELDS *
  WHERE ...
  APPENDING CORRESPONDING FIELDS OF TABLE @itab.

SELECT FROM dbtab2
  FIELDS *
  WHERE ...
  INTO CORRESPONDING FIELDS OF TABLE @itab.
```

Combining data from multiple database tables into one internal table using an [inner
join](https://help.sap.com/docs/abap-cloud/abap-keyword/inner-join).
The following example uses the [`INNER JOIN`](https://help.sap.com/docs/abap-cloud/abap-keyword/select-from-join) addition. Note that the field list includes fields from both tables. The fields are referred to using `~`.
``` abap
SELECT db1~comp1, db1~comp2, db2~comp_abc, db2~comp_xyz ...
  FROM db1
  INNER JOIN db2 ON db1~comp1 = db2~comp1
  INTO TABLE @DATA(it_join_result).
```

Populating an internal table from a database table using
[subqueries](https://help.sap.com/docs/abap-cloud/abap-keyword/subquery).
The following two examples populate an internal table from a database table. In the first example, a subquery is specified in the
`WHERE` clause with the `NOT IN` addition. It checks whether a value matches a value in a set of values
specified in parentheses. The second example populates an internal table depending on data in another table. A subquery with the `EXISTS` addition is specified in
the `WHERE` clause. In this
case, the result of the subquery, which is another
`SELECT` statement, is checked to see if an entry exists in
a table based on the specified conditions.

``` abap
SELECT comp1, comp2, ...
  FROM dbtab
  WHERE comp1 NOT IN ( a, b, c ... )
  INTO TABLE @DATA(it_subquery_result1).

SELECT comp1, comp2, ...
  FROM db1
  WHERE EXISTS ( SELECT 'X' FROM db2
                 WHERE comp1 = db1~comp1 )
  INTO TABLE @DATA(it_subquery_result2).
```

Populating an internal table from a table based on the existence of data in
another table using the [`FOR ALL ENTRIES`](https://help.sap.com/docs/abap-cloud/abap-keyword/select-for-all-entries) addition.

> [!NOTE] 
> Make sure that the internal table you are reading from is not initial. Therefore, it is recommended that you use a subquery as shown above: `... ( SELECT ... FROM ... WHERE ... ) ...`.

``` abap
IF itab IS NOT INITIAL.

  SELECT dbtab~comp1, dbtab~comp2, ...
    FROM dbtab
    FOR ALL ENTRIES IN @itab
    WHERE comp1 = @itab-comp1
    INTO TABLE @DATA(it_select_result).

ENDIF.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### SELECT Queries with Internal Tables as Data Sources

**General rule**: Use `SELECT` with internal tables as a data source only when SQL functionality, such as joins, exceeds ABAP statements.

**Technical considerations**:
- The [ABAP SQL in-memory engine](https://help.sap.com/docs/abap-cloud/abap-keyword/abap-sql-in-memory-engine) manages read access with ABAP SQL `SELECT` statements for tabular data within the memory of an [Application Server ABAP (AS ABAP)](https://help.sap.com/docs/abap-cloud/abap-keyword/application-server-abap). The tabular data can include:
  - Database table data (such as data from DDIC database tables or CDS entities) buffered in the [table buffer](https://help.sap.com/docs/abap-cloud/abap-keyword/application-server-abap) within AS ABAP. Buffering ability is determined by specifications in the artifacts. If the data isn't buffered, the engine can't handle it, and the SQL statement is processed on the database.
  - Internal tables present in the current internal session. They are treated like DDIC database tables. ABAP types are mapped to corresponding [built-in DDIC types](https://help.sap.com/docs/abap-cloud/abap-keyword/built-in-ddic-type).
- The ABAP SQL in-memory engine processes data on AS ABAP, not the database server. If a `SELECT` statement using internal tables as data sources includes elements beyond the engine's capability (for example, most subqueries aren't supported; see detailed restrictions [here](https://help.sap.com/docs/abap-cloud/abap-keyword/abap-sql-in-memory-engine-restrictions)), the internal table content is transferred to a temporary database table before the query executes. Only components involved in the read access are transferred.
- In such cases, the SQL statement runs directly on the database server, not within AS ABAP. If the compiler identifies a statement the ABAP SQL in-memory engine can't handle, a syntax warning occurs. You can suppress this warning using the pragma `##itab_db_select`.
- Currently, queries with multiple internal tables can only proceed if the ABAP SQL in-memory engine can manage them on AS ABAP directly. Transferring more than one internal table to the database is currently not supported.
- The result of the ABAP SQL in-memory engine processing is identical to processing the read access directly on the database.

**Using internal tables as data sources in ABAP SQL SELECT statements**:

- You must specify internal tables as [host variables](https://help.sap.com/docs/abap-cloud/abap-keyword/host-variable) with an `@` prefix and give them an alias.
   ``` abap
   SELECT comp1, comp2, ...
      FROM @itab AS it_alias
      WHERE ...
      INTO TABLE @DATA(itab_sel).
   ```
- Internal tables are treated like DDIC database tables, which leads to specific behaviors such as:
  - They are handled like [client-independent](https://help.sap.com/docs/abap-cloud/abap-keyword/client-independent) database tables, and the first table column is not automatically considered a client column. You can change this default behavior using the `DECLARE CLIENT` addition. For example, if the internal table specifies a key that is not specified at the beginning of the line type, you cannot use `SELECT` to retrieve data from the table. 
  ```abap
  TYPES: BEGIN OF s,
          comp1 TYPE i,
          comp2 TYPE i,
          comp3 TYPE i,
         END OF s.
  DATA itab TYPE TABLE OF s WITH KEY comp3.
  "SELECT SINGLE * FROM @itab AS tab INTO @DATA(line).
  ```
  - You cannot use deep and nested components of internal tables in `SELECT` statements.
  - The type `string` is supported only if declared as a reference to the built-in dictionary type `sstring`.
- A key advantage of using `SELECT` statements with internal tables as data sources is the access to ABAP SQL's extensive functionalities, like aggregate expressions.
- They can serve as an alternative to the `READ TABLE` or `LOOP AT` statements if the ABAP SQL in-memory engine can process the data without requiring a database transfer.
- Note the general rule: You should use `SELECT` with internal tables as a data source only when SQL functionality exceeds that of ABAP statements, such as in joins. For tasks achievable with ABAP statements, it is preferable to use them as they are optimized for internal tables and offer better performance.

The following example finds duplicate entries in internal tables. It uses a `SELECT` statement with the internal table as the data source. However, since the statement executes on the database, a syntax warning appears unless suppressed by the pragma. An advisable alternative is the internal-table-specific `LOOP AT` statement, which is optimized for operations on internal tables.


```abap
TYPES: BEGIN OF s_demo,
          comp1 TYPE i,
          comp2 TYPE c LENGTH 3,
        END OF s_demo,
        ty_tab_demo TYPE TABLE OF s_demo WITH EMPTY KEY.

DATA(it) = VALUE ty_tab_demo(
  ( comp1 = 1 comp2 = 'A' )
  ( comp1 = 1 comp2 = 'B' )
  ( comp1 = 1 comp2 = 'C' )
  ( comp1 = 2 comp2 = 'A' )
  ( comp1 = 2 comp2 = 'E' )
  ( comp1 = 1 comp2 = 'D' )
  ( comp1 = 3 comp2 = 'D' )
  ( comp1 = 3 comp2 = 'G' )
  ( comp1 = 4 comp2 = 'C' )
  ( comp1 = 5 comp2 = 'A' ) ).

"------------------ SELECT ------------------
"Note: The SELECT command is executed on the database. Therefore, the pseudo
"comment is include to suppress a syntax warning.
SELECT comp1, COUNT(*) AS count
  FROM @it AS it
  GROUP BY comp1
  HAVING COUNT(*) > 1
  INTO TABLE @DATA(duplicates_sql) ##ITAB_DB_SELECT.

"------------------ LOOP AT ------------------ 
TYPES: BEGIN OF duplicates_struc,
          comp1 TYPE s_demo-comp1,
          count TYPE i,
        END OF duplicates_struc,
        ty_tab_duplicates TYPE TABLE OF duplicates_struc WITH EMPTY KEY.

DATA duplicates_loop_at TYPE ty_tab_duplicates.
LOOP AT it INTO DATA(wa) GROUP BY ( comp = wa-comp1 size = GROUP SIZE ) ASCENDING REFERENCE INTO DATA(group_ref).

  IF group_ref->size > 1.
    APPEND VALUE #( comp1 = group_ref->comp count = group_ref->size ) TO duplicates_loop_at.
  ENDIF.

ENDLOOP.
```


**More information**:
- [Restrictions](https://help.sap.com/docs/abap-cloud/abap-keyword/abap-sql-in-memory-engine-restrictions)
- See details on the various ABAP SQL functionalities in the ABAP Keyword Documentation and in the [ABAP SQL cheat sheet](03_ABAP_SQL.md). 

The following example explores various `SELECT` queries with internal tables as data sources. To try it out, create a demo class named `zcl_demo_abap`. If it already exists, reuse it. Otherwise, create a new class with a different name. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. The example uses objects of the ABAP cheat sheets repository and is set up to display output in the console.

Example: 

```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.

ENDCLASS.



CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.

    "----------- Exploiting ABAP SQL functionality with internal tables -----------

    TYPES int_tab_type TYPE TABLE OF i WITH EMPTY KEY.
    DATA(itab_a) = VALUE int_tab_type( ( 1 ) ( 32 ) ( 100 ) ( -24 ) ( 17 ) ( 99 ) ).

    "SELECT query with an internal table as data source
    "The example uses an aggregate expression. It is statically
    "detected that the query cannot be processed by the ABAP SQL
    "engine. The data must be passed to the database. Consequently,
    "a syntax warning is displayed. It can be suppressed by a pragma.
    SELECT MAX( table_line ) AS max_val
      FROM @itab_a AS it
      INTO @DATA(max_a).

    "100
    SELECT MAX( table_line ) AS max_val ##itab_db_select
     FROM @itab_a AS it
     INTO @DATA(max_b).

    out->write( max_a ).
    out->write( max_b ).

    "Using the LIKE addition in the WHERE clause to extract internal table
    "entries matching a specific pattern.
    TYPES: BEGIN OF s1,
             a TYPE c LENGTH 3,
             b TYPE i,
           END OF s1,
           it_type_1 TYPE TABLE OF s1 WITH EMPTY KEY.
    DATA(itab_b) = VALUE it_type_1( ( a = 'abc' b = 1 )
                                    ( a = 'zbc' b = 2 )
                                    ( a = 'bde' b = 3 )
                                    ( a = 'yde' b = 4 ) ).

    SELECT a, b
      FROM @itab_b AS it_alias
      WHERE a LIKE '%bc'
      INTO TABLE @DATA(select_like_result).

*A      B
*abc    1
*zbc    2

    out->write( select_like_result ).

    "----------- Using a SELECT loop with an internal table as data source -----------

    TYPES: BEGIN OF s2,
             comp1 TYPE c LENGTH 2,
             comp2 TYPE i,
           END OF s2,
           it_type_2 TYPE TABLE OF s2 WITH EMPTY KEY.

    DATA(itab_c) = VALUE it_type_2( ( comp1 = 'aa' comp2 = 2 )
                                    ( comp1 = 'zz' comp2 = 9 )
                                    ( comp1 = 'dd' comp2 = 1 )
                                    ( comp1 = 'rr' comp2 = 7 )
                                    ( comp1 = 'tt' comp2 = 5 )
                                    ( comp1 = 'bb' comp2 = 6 ) ).

    DATA itab_d TYPE int_tab_type.

    "The following SELECT loop specifies an internal table as data source.
    "The loop sequence is defined by a sort order. Such a functionality is
    "not available with LOOP AT.
    SELECT comp2
           FROM @itab_c AS it
           ORDER BY comp2 DESCENDING
           INTO @DATA(wa).
      INSERT wa INTO TABLE itab_d.
    ENDSELECT.

*9
*7
*6
*5
*2
*1

    out->write( itab_d ).

    "------------------- Joins with internal tables -------------------

    TYPES: BEGIN OF s3,
             a TYPE c LENGTH 3,
             b TYPE c LENGTH 3,
             c TYPE i,
           END OF s3,
           it_type_3 TYPE TABLE OF s3 WITH EMPTY KEY.

    DATA(itab_e) = VALUE it_type_3( ( a = 'aaa' b = 'bbb' c = 1 )
                                    ( a = 'ccc' b = 'ddd' c = 1 )
                                    ( a = 'eee' b = 'fff' c = 2 ) ).

    DATA(itab_f) = VALUE it_type_3( ( a = 'ggg' b = 'hhh' c = 1 )
                                    ( a = 'iii' b = 'jjj' c = 1 )
                                    ( a = 'kkk' b = 'lll' c = 3 ) ).

    "No syntax warning. The internal tables can be processed by the
    "ABAP SQL engine.
    SELECT it_alias1~a, it_alias2~b
      FROM @itab_e AS it_alias1
      INNER JOIN @itab_f AS it_alias2 ON it_alias1~c = it_alias2~c
      INTO TABLE @DATA(itab_g).

*A      B
*aaa    hhh
*aaa    jjj
*ccc    hhh
*ccc    jjj

    out->write( itab_g ).

    "Join with a database table and an internal table

    "Preparing a demo database table and an internal table
    DELETE FROM zdemo_abap_tab1.
    INSERT zdemo_abap_tab1 FROM TABLE @( VALUE #( ( key_field = 1 char1 = 'aaa' )
                                                  ( key_field = 2 char1 = 'bbb' )
                                                  ( key_field = 3 char1 = 'ccc' ) ) ).

    TYPES it_type_4 TYPE TABLE OF zdemo_abap_tab1 WITH EMPTY KEY.
    DATA(itab_h) = VALUE it_type_4( ( key_field = 1 char2 = 'zzz' )
                                    ( key_field = 2 char2 = 'yyy' ) ).

    SELECT db~key_field, db~char1, it~char2
      FROM zdemo_abap_tab1 AS db
      INNER JOIN @itab_h AS it ON it~key_field = db~key_field
      INTO TABLE @DATA(itab_i).

*KEY_FIELD    CHAR1    CHAR2
*1            aaa      zzz
*2            bbb      yyy

    out->write( itab_i ).
  ENDMETHOD.
ENDCLASS.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>


#### Restrictions Regarding Internal Tables as Data Sources in ABAP SQL SELECT Statements

- This excursion is intended to underscore the restrictions mentioned above and in the [documentation](https://help.sap.com/docs/abap-cloud/abap-keyword/abap-sql-in-memory-engine-restrictions) in more detail when selecting from internal tables. 
- Components having deep types cannot be included, for example, in the `SELECT` list or `WHERE` clause. 
- Among the non-allowed types of internal table components are strings (as they are deep types) and `utclong`.
- Note that only those fields are checked (and sent to the database) that are actually used (as shown in the example below). 
- However, the type string is allowed if it is declared using the built-in dictionary type `sstring` (for example, a component typed with a [data element](https://help.sap.com/docs/abap-cloud/abap-keyword/ddic-data-element) or a [CDS simple type](https://help.sap.com/docs/abap-cloud/abap-keyword/cds-simple-type) that uses `sstring`).

The following example demonstrates various `SELECT` statements. A demo internal table has a component that is typed with a CDS simple type, which can be created as follows:
- In ADT, right-click your pacakage, and choose *New -> Other Repository Object* 
- Insert *type* and select *Type* under *Core Data Services*.
- Choose *Next* and provide a name (e.g. `zdemo_abap_string`) and a description.
- Choose *Finish*.
- Find more information on CDS simple types [here](https://help.sap.com/docs/abap-cloud/abap-keyword/abap-cds-simple-types).

The code of the CDS simple type may look as follows: 

```abap
@EndUserText.label: 'String type'
define type zdemo_abap_string: abap.sstring( 1333 );
```

Commented code example:

```abap
*&---------------------------------------------------------------------*
*& Internal table having a component of type string
*&---------------------------------------------------------------------*

"Creating and populating an internal table that includes a component that is
"typed with type string
TYPES: BEGIN OF s1,
         comp1 TYPE i,
         comp2 TYPE c LENGTH 3,
         comp3 TYPE string,
       END OF s1,
       tab_type_1 TYPE TABLE OF s1 WITH EMPTY KEY.
DATA(itab1) = VALUE tab_type_1( ( comp1 = 1 comp2 = 'aaa' comp3 = `ABAP` ) ).

"Columns of type string cannot be used in SELECT statements that
"select from internal tables (* selects all fields). Therefore, the
"following statements are commented out.

"SELECT SINGLE * FROM @itab1 AS it WHERE comp1 = 1 INTO @DATA(res1).
"SELECT SINGLE comp1 FROM @itab1 AS it where comp3 = `ABAP` INTO @DATA(res2).
"SELECT SINGLE comp3 FROM @itab1 AS it where comp1 = 1 INTO @DATA(res3).

"However, the following statements work. No component of type string is involved.
SELECT SINGLE comp1 FROM @itab1 AS it WHERE comp2 = 'aaa' INTO @DATA(res4).
SELECT SINGLE comp1, comp2 FROM @itab1 AS it INTO @DATA(res5).

*&---------------------------------------------------------------------*
*& Internal table having a component typed with a CDS simple type (sstring)
*&---------------------------------------------------------------------*

"Creating and populating an internal table that includes a component that is typed
"with a CDS simple type (sstring). Note: Built-in DDIC types such as sstring cannot
"directly be used in ABAP statements, except for typed literals.
TYPES: BEGIN OF s2,
         comp1 TYPE i,
         comp2 TYPE c LENGTH 3,
         comp3 TYPE zdemo_abap_string,
       END OF s2,
       tab_type_2 TYPE TABLE OF s2 WITH EMPTY KEY.
DATA(itab2) = VALUE tab_type_2( ( comp1 = 1 comp2 = 'aaa' comp3 = `ABAP` ) ).

"Unlike above, the following SELECT statements are possible
SELECT SINGLE * FROM @itab2 AS it WHERE comp1 = 1 INTO @DATA(res6).
SELECT SINGLE comp1 FROM @itab2 AS it WHERE comp3 = `ABAP` INTO @DATA(res7).
SELECT SINGLE comp1, comp3 FROM @itab2 AS it WHERE comp2 = 'aaa' AND comp3 = `ABAP` INTO @DATA(res8).
"Note: `ABAP` represents a literal of type string. When specifying it here
"like it is specified above, there is an implicit conversion. The following
"example uses a typed literal.
SELECT SINGLE comp1, comp2, comp3 FROM @itab2 AS it WHERE comp3 = sstring`ABAP` INTO @DATA(res9).
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

#### Excursion: Joining/Merging Internal Tables into Internal Tables

The following code snippets demonstrate joining/merging the content of two simple internal tables into another table. There may be several ways to achieve this. Here, the intention is to give an idea and, in particular, to emphasize SQL functionalities also available for internal tables (note the restrictions mentioned above and in the documentation).

Assumptions:
- The target table is either created inline or exists and includes components from the source tables or components that can be mapped.
- One or more components are common between the source tables to perform a join or merge the table content.

The code snippet shows a selection of syntax options and includes the following statements:
- Joins with `SELECT` (`INNER JOIN`, `LEFT OUTER JOIN`, CTE)
- Loops with `LOOP AT` statements, `FOR` loops using the `VALUE` and `REDUCE` operators

```abap
"Creating two internal tables whose content will be joined. The shared
"value is represented by the key1 and key2 components.
"Sorted tables are used in the example (having key1/key2 as unique keys)
"to have unique values to perform joins.
TYPES: BEGIN OF s1,
            key1 TYPE i,
            a    TYPE c LENGTH 1,
            b    TYPE c LENGTH 1,
            c    TYPE c LENGTH 1,
        END OF s1,
        tab_type1 TYPE SORTED TABLE OF s1 WITH UNIQUE KEY key1,
        BEGIN OF s2,
            key2 TYPE i,
            d    TYPE c LENGTH 1,
            e    TYPE c LENGTH 1,
        END OF s2,
        tab_type2 TYPE SORTED TABLE OF s2 WITH UNIQUE KEY key2.

"Populating demo internal tables
DATA(itab1) = VALUE tab_type1( ( key1 = 1 a = 'a' b = 'b'  c = 'c' )
                               ( key1 = 2 a = 'd' b = 'e'  c = 'f' )
                               ( key1 = 3 a = 'g' b = 'h'  c = 'i' ) ).

DATA(itab2) = VALUE tab_type2( ( key2 = 1 d = 'j' e = 'k' )
                               ( key2 = 2 d = 'l' e = 'm' ) ).

"SELECT statement, inner join
"Note: With the inner join, the target table contains all
"combinations of rows for whose columns the join condition
"is true.
SELECT a~key1, a~a, a~b, b~d, b~e
    FROM @itab1 AS a
    INNER JOIN @itab2 AS b ON a~key1 = b~key2
    INTO TABLE @DATA(itab3).

*Result
*KEY1    A    B    D    E
*1       a    b    j    k
*2       d    e    l    m

"SELECT statement, left outer join
"In contrast to the inner join above, the target table here
"also contains the table row of the first table for which
"no equivalent row exists in the second table.
SELECT a~key1, a~a, a~b, b~d, b~e
    FROM @itab1 AS a
    LEFT OUTER JOIN @itab2 AS b ON a~key1 = b~key2
    INTO TABLE @DATA(itab4).

*Result
*KEY1    A    B    D    E
*1       a    b    j    k
*2       d    e    l    m
*3       g    h

*&---------------------------------------------------------------------*
*& Note: The following statements produce the same result as the
*& previous example (itab4).
*&---------------------------------------------------------------------*

"Common table expression
WITH +it1 AS ( SELECT a~key1, a~a, a~b FROM @itab1 AS a ),
     +it2 AS ( SELECT b~key2, b~d, b~e FROM @itab2 AS b )
SELECT +it1~key1, +it1~a, +it1~b, +it2~d, +it2~e FROM +it1 LEFT JOIN +it2 ON +it1~key1 = +it2~key2
INTO TABLE @DATA(itab5).

"LOOP statements
"Using the CORRESPONDING operator to assign identically named components, 
"BASE retains existing content
"The assignment with CORRESPONDING ... BASE ... includes a table expression
"in which table lines are read and inserted based on the key mapping. With the
"OPTIONAL addition, errors can be avoided if a line does not exist.
DATA itab6 LIKE itab4.
LOOP AT itab1 INTO DATA(wa1).
    INSERT CORRESPONDING #( wa1 ) INTO TABLE itab6 REFERENCE INTO DATA(ref).
    ref->* = CORRESPONDING #( BASE ( ref->* ) VALUE #( itab2[ key2 = ref->key1 ] OPTIONAL ) ).
ENDLOOP.
"Assume the second table's shared component was also key1. In the second CORRESPONDING
"you could then work with the EXCEPT addition to not overwrite the identically named
"component.

"Example similar to the previous one
"Also here, a table expression is used to read a line from
"the second internal table. The INSERT statement (without
"CORRESPONDING) includes the concrete value assignments
"with the VALUE operator.
DATA itab7 LIKE itab4.
LOOP AT itab1 INTO DATA(wa2).
    DATA(line) = VALUE #( itab2[ key2 = wa2-key1 ] OPTIONAL ).

    INSERT VALUE #( key1 = wa2-key1
                    a = wa2-a
                    b = wa2-b
                    d = line-d
                    e = line-e ) INTO TABLE itab7.
ENDLOOP.

"Example using a FOR loop with the VALUE operator
TYPES tt_type3 LIKE itab4.
DATA(itab8) = VALUE tt_type3( FOR wa3 IN itab1
                              ( key1 = wa3-key1
                                a = wa3-a
                                b = wa3-b
                                d = VALUE #( itab2[ key2 = wa3-key1 ]-d OPTIONAL )
                                e = VALUE #( itab2[ key2 = wa3-key1 ]-e OPTIONAL ) ) ).

"Similar example that includes a LET expression
DATA(itab9) = VALUE tt_type3( FOR wa4 IN itab1
                              LET tab_line = VALUE #( itab2[ key2 = wa4-key1 ] OPTIONAL ) IN
                              ( key1 = wa4-key1
                                a = wa4-a
                                b = wa4-b
                                d = tab_line-d
                                e = tab_line-e ) ).

"Example using a FOR loop with the REDUCE operator and LET
DATA(itab10) = REDUCE tt_type3( INIT tab = VALUE #( )
                                FOR wa5 IN itab1
                                LET tableline = VALUE #( itab2[ key2 = wa5-key1 ] OPTIONAL ) IN
                                NEXT tab = VALUE #( BASE tab
                                ( key1 = wa5-key1
                                  a = wa5-a
                                  b = wa5-b
                                  d = tableline-d
                                  e = tableline-e ) ) ).
```


<p align="right"><a href="#top">⬆️ back to top</a></p>

## Excursions

### Secondary Table Keys

This section serves as an overview of specific aspects of secondary table keys in internal tables. Some of these topics are also discussed in previous sections.

#### Secondary Table Keys in a Nutshell

<table>

<tr>
<th> Subject </th> <th> Notes </th>
</tr>

<tr>
<td> 

General aspects

 </td>

 <td> 

Secondary table keys:
- Optional for all table categories (up to 15 secondary table keys): standard, sorted, and hashed.
- Can be:
  - Unique or non-unique sorted keys 
  - Unique hash keys
- Have self-defined names (in contrast to the predefined name `primary_key` for the primary table key). An alias name can be specified. Note that alias names for the primary table key are also possible.

[Secondary table index](https://help.sap.com/docs/abap-cloud/abap-keyword/secondary-table-index):
- Created internally for each sorted secondary key. 
- Allows index access to hashed tables via a sorted secondary table key. In this case, `sy-tabix` is set.

 </td>
</tr>

<tr>
<td> 

How to declare

 </td>

 <td> 

Note that the following snippet demonstrates internal table declarations using `DATA` only. You can create table types with the `TYPES` statement. A more comprehensive snippet is provided further down.

```abap
"Secondary table key specified for a standard table
DATA it_std TYPE TABLE OF zdemo_abap_flsch                    
  WITH NON-UNIQUE KEY carrid connid                         "primary table key
  WITH UNIQUE SORTED KEY cities COMPONENTS cityfrom cityto. "secondary table key

"Secondary table key specified for a hashed table
DATA it_hashed TYPE HASHED TABLE OF zdemo_abap_flsch 
  WITH UNIQUE KEY carrid connid                                    "primary table key
  WITH NON-UNIQUE SORTED KEY airports COMPONENTS airpfrom airpto.  "secondary table key 

"Secondary table key specified for a sorted table
DATA it_sorted TYPE SORTED TABLE OF zdemo_abap_flsch              
  WITH UNIQUE KEY carrid connid                                     "primary table key
  WITH UNIQUE HASHED KEY countries COMPONENTS countryfr countryto.  "secondary table key

"Specifying multiple secondary keys are possible
DATA it_multi TYPE TABLE OF zdemo_abap_flsch
  WITH NON-UNIQUE KEY primary_key COMPONENTS carrid connid      "primary table key
  WITH NON-UNIQUE SORTED KEY cities COMPONENTS cityfrom cityto  "secondary table key 1 
  WITH UNIQUE HASHED KEY airports COMPONENTS airpfrom airpto.   "secondary table key 2

"Specifying alias names for table keys
DATA it_key_alias TYPE SORTED TABLE OF zdemo_abap_flsch
  WITH NON-UNIQUE KEY primary_key ALIAS pk COMPONENTS carrid connid        "primary table key 
  WITH NON-UNIQUE SORTED KEY cities ALIAS sk_c COMPONENTS cityfrom cityto  "secondary table key 1 
  WITH UNIQUE HASHED KEY airports ALIAS sk_a COMPONENTS airpfrom airpto.   "secondary table key 2
```

 </td>
</tr>

<tr>
<td> 

When and why to use

 </td>

 <td> 

- Accessing tables with secondary table keys is always optimized, enhancing read performance.
- Use cases for secondary table keys include the following:
  - Enabling different key accesses for an internal table
  - Providing additional optimized key access for internal tables, even for standard tables that do not offer optimized access by default
  - Enabling index access for hashed tables using sorted secondary table keys
  - Ensuring unique entries in standard tables where primary table keys cannot be unique. The benefits of guaranteeing uniqueness through a secondary table key may justify the additional administrative costs for smaller tables.
  - Typically used for large internal tables that are populated once and changed infrequently
  - Non-unique sorted secondary table keys are especially suitable for existing internal tables that are augmented with a table key specification, as this change does not affect existing statements, preventing code breakage due to key non-uniqueness.
- Refer to the notes below regarding the associated administrative costs.

 </td>
</tr>

<tr>
<td> 

How to use

 </td>

 <td> 

- By default, internal tables are accessed using the primary table key. When using a secondary table key, you must specify the key name or its alias. 
- Secondary table keys are not selected and used automatically. If a secondary table key is not specified in a processing statement, the system always uses the primary table key or primary table index.  
- You can use secondary table keys in internal table processing statements such as:  
  - `READ TABLE`  
  - Table expressions  
  - `LOOP AT` (to control the processing sequence and conditions with a secondary table key)  
  - `INSERT` (allows to specify secondary table keys for the source table when inserting multiple lines)  
  - `APPEND` (refer to the comment on `INSERT`)  
  - `MODIFY`  
  - `DELETE`  
- These statements support additions like `WITH ... KEY ... COMPONENTS ...` or `USING KEY`, which allow you to specify the key explicitly.

 </td>
</tr>

<tr>
<td> 

Additional notes

 </td>

 <td> 

- Defining secondary table keys incurs extra administrative costs, including increased memory usage and key updates.
- Unique secondary table keys update immediately, while non-unique secondary table keys only update when the table is accessed using the key.
- For hash keys, additional hashing administration and a separate secondary table index for each sorted key are necessary.
- Reserve the use of secondary table keys for situations where their benefits exceed the associated costs. It is generally not advisable to use secondary table keys for very small tables or if you frequently change the table's content.
- For more details, see the programming guidelines for secondary keys: [Secondary Key Guideline (F1 docu for standard ABAP)](https://help.sap.com/doc/abapdocu_latest_index_htm/latest/en-US/abensecondary_key_guidl.html).
- Write protection for key fields of a secondary table key applies only when the secondary table key is used within a `LOOP` or `MODIFY` statement. Otherwise, the secondary table key fields are not write-protected.

 </td>
</tr>

</table>

<p align="right"><a href="#top">⬆️ back to top</a></p>


#### Declaration Options

The code snippet shows internal table declarations, illustrating the specification of secondary table keys.

```abap
"Demo structured type
TYPES: BEGIN OF s,
            comp1 TYPE i,
            comp2 TYPE i,
            comp3 TYPE c LENGTH 3,
        END OF s.

*&---------------------------------------------------------------------*
*& Internal table declaration options with secondary table keys
*&---------------------------------------------------------------------*

"-------------------- Standard tables --------------------

"Standard table with non-unique sorted secondary table key
DATA it_std_non_uni_so_sk TYPE TABLE OF s WITH EMPTY KEY
                                          WITH NON-UNIQUE SORTED KEY nu_so COMPONENTS comp1.

"Standard table with unique sorted secondary table key
DATA it_std_uni_so_sk TYPE TABLE OF s WITH EMPTY KEY
                                      WITH UNIQUE SORTED KEY uni_so COMPONENTS comp1.

"Standard table with hashed secondary table key
DATA it_std_hash_sk TYPE TABLE OF s WITH EMPTY KEY
                                    WITH UNIQUE HASHED KEY hak COMPONENTS comp1.

"-------------------- Sorted tables --------------------

"Sorted table with non-unique sorted secondary table key
DATA it_so_non_uni_so_sk TYPE SORTED TABLE OF s WITH NON-UNIQUE KEY comp1
                                                WITH NON-UNIQUE SORTED KEY nu_so COMPONENTS comp2.

"Sorted table with non-unique sorted secondary table key
DATA it_so_uni_so_sk TYPE SORTED TABLE OF s WITH NON-UNIQUE KEY comp1
                                            WITH UNIQUE SORTED KEY uni_so COMPONENTS comp2.

"Sorted table with hashed secondary table key
DATA it_so_hash_sk TYPE SORTED TABLE OF s WITH NON-UNIQUE KEY comp1
                                          WITH UNIQUE HASHED KEY hak COMPONENTS comp2.

"-------------------- Hashed tables --------------------

"Hashed table with non-unique sorted secondary table key
DATA it_ha_non_uni_so_sk TYPE HASHED TABLE OF s WITH UNIQUE KEY comp1
                                                WITH NON-UNIQUE SORTED KEY nu_so COMPONENTS comp2.

"Hashed table with non-unique sorted secondary table key
DATA it_ha_uni_so_sk TYPE HASHED TABLE OF s WITH UNIQUE KEY comp1
                                            WITH UNIQUE SORTED KEY uni_so COMPONENTS comp2.

"Hashed table with hashed secondary table key
DATA it_ha_hash_sk TYPE HASHED TABLE OF s WITH UNIQUE KEY comp1
                                          WITH UNIQUE HASHED KEY hak COMPONENTS comp2.

"-------------------- Secondary table keys with alias names --------------------

"Standard table with non-unique sorted secondary table key
DATA it_std_non_uni_so_sk_al TYPE TABLE OF s WITH EMPTY KEY
                                             WITH NON-UNIQUE SORTED KEY nu_so ALIAS s1 COMPONENTS comp1.

"Sorted table with non-unique sorted secondary table key
DATA it_so_non_uni_so_sk_al TYPE SORTED TABLE OF s WITH NON-UNIQUE KEY comp1
                                                   WITH NON-UNIQUE SORTED KEY nu_so ALIAS s2 COMPONENTS comp2.

"Hashed table with hashed secondary table key
DATA it_ha_hash_sk_al TYPE HASHED TABLE OF s WITH UNIQUE KEY comp1
                                             WITH UNIQUE HASHED KEY hak ALIAS s3 COMPONENTS comp2.

*&---------------------------------------------------------------------*
*& Table type declaration
*&---------------------------------------------------------------------*

"Table type: Hashed table with hashed secondary table key
TYPES ha_hash_sk_al TYPE HASHED TABLE OF s WITH UNIQUE KEY comp1
                                           WITH UNIQUE HASHED KEY hak ALIAS s3 COMPONENTS comp2.

DATA it_ha_hash_sk_al_2 TYPE ha_hash_sk_al.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

#### Using Secondary Table Keys in Internal Table Processing Statements

The following example illustrates various internal table processing statements using secondary table keys. The snippets primarily use a demo table with a non-unique sorted secondary table key to demonstrate the statements without risking duplicate keys. 

> [!NOTE]  
> When adding content to internal tables declared with non-unique sorted secondary table keys, entries with identical keys are placed above existing entries.

Expand the following collapsible section for example code. To try it out, create a demo class named `zcl_demo_abap`, or reuse it if it already exists. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. The example is set up to display output in the console.

<details>
  <summary>🟢 Click to expand for example code</summary>
  <!-- -->

<br>


```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.
    "Demo structured type
    TYPES: BEGIN OF s,
             comp1 TYPE i,
             comp2 TYPE i,
             comp3 TYPE c LENGTH 3,
           END OF s.

    "Internal table declarations to work with in the example
    DATA it_std_empty_pr_key TYPE TABLE OF s WITH EMPTY KEY.

    "Standard table with non-unique sorted secondary table key
    DATA it_std_non_uni_so_sk TYPE TABLE OF s WITH EMPTY KEY
                                              WITH NON-UNIQUE SORTED KEY nu_so COMPONENTS comp1.

    "Standard table with unique sorted secondary table key
    DATA it_std_uni_so_sk TYPE TABLE OF s WITH EMPTY KEY
                                          WITH UNIQUE SORTED KEY uni_so COMPONENTS comp1.

    "Standard table with hashed secondary table key
    DATA it_std_hash_sk TYPE TABLE OF s WITH EMPTY KEY
                                        WITH UNIQUE HASHED KEY hak COMPONENTS comp1.

    "Dummy table to illustrate the secondary table index
    DATA it_demo_table_key_index TYPE TABLE OF s WITH EMPTY KEY.

    METHODS:
      set_example_divider IMPORTING out  TYPE REF TO if_oo_adt_classrun_out
                                    text TYPE string,
      m01_populate_itabs IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m02_loop_at IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m03_read_table IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m04_table_expressions IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m05_insert IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m06_append IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m07_modify IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string,
      m08_delete IMPORTING out TYPE REF TO if_oo_adt_classrun_out text TYPE string.
ENDCLASS.

CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.
    "Populating internal table with demo values
    it_std_empty_pr_key = VALUE #( ( comp1 = 3 comp2 = 333 comp3 = 'i' )
                                   ( comp1 = 1 comp2 = 111 comp3 = 'c' )
                                   ( comp1 = 4 comp2 = 44 comp3 = 'j' )
                                   ( comp1 = 2 comp2 = 22 comp3 = 'e' )
                                   ( comp1 = 1 comp2 = 11 comp3 = 'b' )
                                   ( comp1 = 3 comp2 = 3 comp3 = 'g' )
                                   ( comp1 = 2 comp2 = 222 comp3 = 'f' )
                                   ( comp1 = 1 comp2 = 1 comp3 = 'a' )
                                   ( comp1 = 2 comp2 = 2 comp3 = 'd' )
                                   ( comp1 = 3 comp2 = 33 comp3 = 'h' )
                                   ( comp1 = 4 comp2 = 444 comp3 = 'k' )
                                   ( comp1 = 4 comp2 = 4 comp3 = 'l' ) ).

    "Dynamically calling methods of the class
    "The method names are retrieved using RTTI. For more information, refer to the
    "Dynamic Programming ABAP cheat sheet.
    "Only those methods should be called that follow the naming convention M + digit.
    DATA(methods) = CAST cl_abap_classdescr( cl_abap_typedescr=>describe_by_object_ref( me ) )->methods.
    SORT methods BY name ASCENDING.

    LOOP AT methods INTO DATA(meth_wa).
      TRY.
          "The find function result indicates that the method name begins (offset = 0) with M and a digit.
          IF find( val = meth_wa-name pcre = `^M\d` case = abap_false ) = 0.
            CALL METHOD (meth_wa-name) EXPORTING out = out text = CONV string( meth_wa-name ).
          ENDIF.
        CATCH cx_root INTO DATA(error).
          out->write( error->get_text( ) ).
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.

  METHOD m01_populate_itabs.

    set_example_divider( out = out text = |{ text }: Populating the internal tables with secondary table keys| ).

    "Assigning the source to the target table
    "The following assignment works as the target table does not specify
    "a unique secondary table key.
    it_std_non_uni_so_sk = it_std_empty_pr_key.

    out->write( `Assignment result (1):` ).

    out->write( it_std_non_uni_so_sk ).

    out->write( |\n| ).

    "Due to unique keys in the target tables and duplicate keys in the
    "source table, the following assignments would trigger a runtime error.
*    it_std_uni_so_sk     = it_std_empty_pr_key.
*    it_std_hash_sk       = it_std_empty_pr_key.

    "Using an INSERT statement to populate the internal table with secondary table keys
    "The source table is looped over, and individual table lines are added to the
    "target table. The statement illustrates that the INSERT statement supports
    "the raising of a catchable exception regarding duplicates and unique secondary
    "table keys.
    LOOP AT it_std_empty_pr_key INTO DATA(wa).
      TRY.
          INSERT wa INTO TABLE it_std_uni_so_sk.
        CATCH cx_sy_itab_duplicate_key INTO DATA(error).
          out->write( error->get_text( ) ).
          out->write( |Affected row: { wa-comp1 }, { wa-comp2 }, { wa-comp3 }| ).
      ENDTRY.
    ENDLOOP.

    out->write( |\n| ).

    out->write( `Assignment result (2):` ).
    out->write( it_std_uni_so_sk ).

    out->write( |\n| ).

    "Using the CORRESPONDING operator and the DISCARDING DUPLICATES addition
    it_std_hash_sk = CORRESPONDING #( it_std_empty_pr_key DISCARDING DUPLICATES ).

    out->write( `Assignment result (3):` ).
    out->write( it_std_hash_sk ).
  ENDMETHOD.

  METHOD m02_loop_at.

    set_example_divider( out = out text = |{ text }: LOOP AT statements using secondary table keys| ).

    "The following examples illustrate the primary and secondary table index.

    "Notes on the resulting table that illustrates the secondary table index of
    "the source table that is looped over using the secondary table key:
    "- Non-unique secondary keys: When assiging table lines, the entries having an
    "  identical key are put on top of existing entries with that key.
    "- Unique secondary keys: The mechanism is similar to above, however, the
    "  entry with identical is discarded - if a statement with appropriate addition
    "  is used. Otherwise, a runtime error occurs since a duplicate key violation
    "  occurs regarding the secondary key.

    CLEAR it_demo_table_key_index.

    "Demonstrating primary table index (no USING KEY addition)
    LOOP AT it_std_non_uni_so_sk INTO DATA(wa).
      APPEND wa TO it_demo_table_key_index.
    ENDLOOP.
    out->write( `Illustrating the primary table index (1):` ).
    out->write( it_demo_table_key_index ).
    out->write( |\n| ).
    DATA(copy) = it_demo_table_key_index.
    CLEAR it_demo_table_key_index.

    "Demonstrating primary table index (USING KEY addition)
    LOOP AT it_std_non_uni_so_sk INTO wa USING KEY primary_key.
      APPEND wa TO it_demo_table_key_index.
    ENDLOOP.
    out->write( `Illustrating the primary table index (2):` ).
    out->write( it_demo_table_key_index ).
    out->write( |\n| ).
    ASSERT copy = it_demo_table_key_index.
    CLEAR it_demo_table_key_index.

    "Demonstrating secondary table index (USING KEY addition)
    LOOP AT it_std_non_uni_so_sk INTO wa USING KEY nu_so.
      APPEND wa TO it_demo_table_key_index.
    ENDLOOP.
    out->write( `Illustrating the secondary table index:` ).
    out->write( it_demo_table_key_index ).

    CLEAR it_demo_table_key_index.
  ENDMETHOD.

  METHOD m03_read_table.

    set_example_divider( out = out text = |{ text }: READ TABLE statements using secondary table keys| ).

    "WITH TABLE KEY addition
    READ TABLE it_std_non_uni_so_sk INTO DATA(wa) WITH TABLE KEY nu_so COMPONENTS comp1 = 1.
    IF sy-subrc = 0.
      DATA(tabix) = sy-tabix.
      out->write( wa ).
      out->write( |\n| ).
      out->write( |Secondary table index: { tabix }| ).
    ELSE.
      out->write( `Table entry not found` ).
    ENDIF.
    out->write( |\n| ).
    out->write( |\n| ).

    READ TABLE it_std_uni_so_sk INTO wa WITH TABLE KEY uni_so COMPONENTS comp1 = 1.

    IF sy-subrc = 0.
      tabix = sy-tabix.
      out->write( wa ).
      out->write( |\n| ).
      out->write( |Secondary table index: { tabix }| ).
    ELSE.
      out->write( `Table entry not found` ).
    ENDIF.

    out->write( |\n| ).
    out->write( |\n| ).

    READ TABLE it_std_hash_sk INTO wa WITH TABLE KEY hak COMPONENTS comp1 = 1.

    IF sy-subrc = 0.
      tabix = sy-tabix.
      out->write( wa ).
      out->write( |\n| ).
      "Hash key -> no sy-tabix value
      out->write( |Secondary table index: { tabix }| ).
    ELSE.
      out->write( `Table entry not found` ).
    ENDIF.

    out->write( |\n| ).
    out->write( |\n| ).

    "WITH KEY addition
    "Allows more components to be specified, not just those of the table key specified
    READ TABLE it_std_non_uni_so_sk INTO wa WITH KEY nu_so COMPONENTS comp1 = 1 comp2 = 111.
    IF sy-subrc = 0.
      tabix = sy-tabix.
      out->write( wa ).
      out->write( |\n| ).
      out->write( |Secondary table index: { tabix }| ).
    ELSE.
      out->write( `Table entry not found` ).
    ENDIF.
    out->write( |\n| ).
    out->write( |\n| ).

    "This entry will not be found.
    READ TABLE it_std_uni_so_sk INTO wa WITH KEY uni_so COMPONENTS comp1 = 1 comp2 = 1.
    IF sy-subrc = 0.
      tabix = sy-tabix.
      out->write( wa ).
      out->write( |\n| ).
      out->write( |Secondary table index: { tabix }| ).
    ELSE.
      out->write( `Table entry not found` ).
    ENDIF.
  ENDMETHOD.

  METHOD m04_table_expressions.

    set_example_divider( out = out text = |{ text }: Table expressions using secondary table keys| ).

    "TABLE KEY addition
    DATA(wa) = it_std_non_uni_so_sk[ TABLE KEY nu_so COMPONENTS comp1 = 1 ].
    out->write( wa ).
    out->write( |\n| ).

    "KEY addition
    wa = it_std_non_uni_so_sk[ KEY nu_so COMPONENTS comp1 = 1 comp2 = 111 ].
    out->write( wa ).
    out->write( |\n| ).

    TRY.
        wa = it_std_uni_so_sk[ KEY uni_so COMPONENTS comp1 = 1 comp2 = 1 ].
        out->write( wa ).
      CATCH cx_sy_itab_line_not_found INTO DATA(not_found).
        out->write( not_found->get_text( ) ).
    ENDTRY.
    out->write( |\n| ).

    "Getting the line index
    DATA(tabix) = line_index( it_std_non_uni_so_sk[ KEY nu_so COMPONENTS comp1 = 1 comp2 = 111 ] ).
    out->write( |Secondary table index: { tabix }| ).
  ENDMETHOD.

  METHOD m05_insert.

    set_example_divider( out = out text = |{ text }: INSERT statements using secondary table keys| ).

    "The example illustrates block-wise insertions into a target internal
    "table with and without using the USING KEY specification. It uses the
    "demo table with a non-unique secondary sorted key.
    "Note that the order for the insertion is affected by the table key
    "specification.

    DATA tab LIKE it_std_non_uni_so_sk.
    DATA copy1 LIKE it_std_non_uni_so_sk.
    DATA copy2 LIKE it_std_non_uni_so_sk.
    copy1 = it_std_non_uni_so_sk.
    copy2 = it_std_non_uni_so_sk.

    tab = VALUE #( ( comp1 = 5 comp2 = 55 comp3 = 'm' )
                   ( comp1 = 4 comp2 = 4444 comp3 = 'n' )
                   ( comp1 = 5 comp2 = 5 comp3 = 'o' ) ).

    "Insert using a secondary table key
    INSERT LINES OF tab USING KEY nu_so INTO TABLE copy1.
    out->write( copy1 ).

    out->write( |\n| ).

    "Insert using the primary table key (implicitly)
    INSERT LINES OF tab INTO TABLE copy2.
    out->write( copy2 ).
    out->write( |\n| ).

    CLEAR it_demo_table_key_index.
    LOOP AT copy1 INTO DATA(wa) USING KEY nu_so.
      APPEND wa TO it_demo_table_key_index.
    ENDLOOP.

    DATA(copy) = it_demo_table_key_index.
    CLEAR it_demo_table_key_index.
    LOOP AT copy2 INTO wa USING KEY nu_so.
      APPEND wa TO it_demo_table_key_index.
    ENDLOOP.

    IF copy = it_demo_table_key_index.
      out->write( `The table indexes reflect the same line sequence.` ).
    ELSE.
      out->write( `The table indexes reflect a different line sequence.` ).
    ENDIF.
    CLEAR it_demo_table_key_index.
  ENDMETHOD.

  METHOD m06_append.
    "See the notes for INSERT above.
    set_example_divider( out = out text = |{ text }: APPEND statements using secondary table keys| ).

    DATA tab LIKE it_std_non_uni_so_sk.
    DATA copy3 LIKE it_std_non_uni_so_sk.
    DATA copy4 LIKE it_std_non_uni_so_sk.
    copy3 = it_std_non_uni_so_sk.
    copy4 = it_std_non_uni_so_sk.

    tab = VALUE #( ( comp1 = 5 comp2 = 55 comp3 = 'm' )
                   ( comp1 = 4 comp2 = 4444 comp3 = 'n' )
                   ( comp1 = 5 comp2 = 5 comp3 = 'o' ) ).

    APPEND LINES OF tab USING KEY nu_so TO copy3.
    out->write( copy3 ).
    out->write( |\n| ).

    APPEND LINES OF tab TO copy4.
    out->write( copy4 ).
    out->write( |\n| ).

    CLEAR it_demo_table_key_index.
    LOOP AT copy3 INTO DATA(wa) USING KEY nu_so.
      APPEND wa TO it_demo_table_key_index.
    ENDLOOP.

    DATA(copy) = it_demo_table_key_index.
    CLEAR it_demo_table_key_index.
    LOOP AT copy4 INTO wa USING KEY nu_so.
      APPEND wa TO it_demo_table_key_index.
    ENDLOOP.

    IF copy = it_demo_table_key_index.
      out->write( `The table indexes reflect the same line sequence.` ).
    ELSE.
      out->write( `The table indexes reflect a different line sequence.` ).
    ENDIF.
    CLEAR it_demo_table_key_index.
  ENDMETHOD.

  METHOD m07_modify.

    set_example_divider( out = out text = |{ text }: MODIFY statements using secondary table keys| ).

    DATA line LIKE LINE OF it_std_non_uni_so_sk.
    line = VALUE #( comp1 = 3 comp2 = 3333 comp3 = '###' ).

    MODIFY TABLE it_std_non_uni_so_sk
       USING KEY nu_so
       FROM line.

    out->write( it_std_non_uni_so_sk ).
    out->write( |\n| ).

    "The illustration of the secondary table index shows that
    "the first entry with comp1 = 3 was changed.
    CLEAR it_demo_table_key_index.
    LOOP AT it_std_non_uni_so_sk INTO DATA(wa) USING KEY nu_so.
      APPEND wa TO it_demo_table_key_index.
    ENDLOOP.
    out->write( it_demo_table_key_index ).
  ENDMETHOD.

  METHOD m08_delete.

    set_example_divider( out = out text = |{ text }: DELETE statements using secondary table keys| ).

    "Retrieving all comp1 = 3 values
    "The line order reflects the order in the secondary table. The comp3
    "value is assigned the table index value reflecting the position in the
    "secondary table index.
    CLEAR it_demo_table_key_index.
    LOOP AT it_std_non_uni_so_sk INTO DATA(wa) USING KEY nu_so WHERE comp1 = 3.
      wa-comp3 = sy-tabix.
      APPEND wa TO it_demo_table_key_index.
    ENDLOOP.
    out->write( it_demo_table_key_index ).
    out->write( |\n| ).

    "This entry gets deleted with the following DELETE statement.
    DATA(first_entry_in_sec_index) = it_demo_table_key_index[ 1 ].

    DATA line LIKE LINE OF it_std_non_uni_so_sk.
    line = VALUE #( comp1 = 3 ).

    DELETE TABLE it_std_non_uni_so_sk FROM line USING KEY nu_so.

    out->write( it_std_non_uni_so_sk ).
    out->write( |\n| ).

    IF line_exists( it_std_non_uni_so_sk[ KEY nu_so comp1 = first_entry_in_sec_index-comp1
                                                    comp2 = first_entry_in_sec_index-comp2  ] ).
      out->write( |The first entry in the secondary table index with the value comp1 = { first_entry_in_sec_index-comp1 } was not deleted.| ).
    ELSE.
      out->write( |The first entry in the secondary table index with the value comp1 = { first_entry_in_sec_index-comp1 } was deleted.| ).
    ENDIF.
  ENDMETHOD.

  METHOD set_example_divider.
    out->write( |\n| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |*& { text }| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |\n| ).
    out->write( |\n| ).
  ENDMETHOD.
ENDCLASS.
```

</details>  

<p align="right"><a href="#top">⬆️ back to top</a></p>

#### Update Behavior and Performance

The following example class illustrates aspects of update behavior and performance concerning the use of secondary table keys in internal tables. Among them:
- For internal tables with non-unique, sorted secondary table keys, the secondary table index does not update immediately. It updates only upon the first access of the table using the secondary table key.
- These tables can be populated quickly, as there are no checks for duplicate entries regarding the secondary table key. However, the recreation of the secondary index should be considered during the first access. Subsequent reads (when not altering the table content) are significantly faster.
- In contrast, internal tables with unique sorted keys update the secondary table index immediately when the table content is modified. This update incurs runtime costs, but subsequent reads remain consistently fast.

> [!NOTE] 
> This example is for [exploration, experimentation, and demonstration](./README.md#%EF%B8%8F-disclaimer). It is not intended for accurate runtime or performance testing and is not a suitable method for such purposes. Due to its simplified nature, results may vary and not be entirely accurate, even across multiple runs. It is similarly set up as the example in section _Exploring Read Access Performance with Internal Tables_. Check more information regarding the setup and, particularly, the disclaimer regarding the runtime measurement there.

The example includes various standard tables with secondary table key specifications:
- Non-unique sorted key
- Unique sorted key
- Unique hashed key
For demonstration purposes, a standard table with non-unique primary table key is included. Here, the access is not optimized by default in standard tables.

The runtime performance evaluations use these comparisons:

1. Multiple reads on internal tables using non-unique keys:
   - The median runtime for reads on the standard table using the non-unique primary table key should show no optimized access, resulting in slow performance.
   - In contrast, other read accesses using secondary table keys are significantly faster. 
   - The example includes reads with the non-unique sorted secondary table key with two flavors: including the first access after population in the measurement and excluding it. The result of the example that includes the first access should indicate the additional effort needed to recreate the secondary index.
      
2. Multiple insertions into an internal table
   - Insert operations into a table with a non-unique sorted secondary key should be faster than into a comparable table with a unique sorted secondary key.
   - Similarly, insertions into a table with a unique hashed secondary key should be slower due to the uniqueness check and administrational effort.

3. Multiple reads on internal tables reflecting secondary table key variants
   - In this example with numerous reads, read access with the hashed secondary table key should demonstrate the fastest performance.
   - Read accesses using both non-unique and unique sorted secondary table keys should be fast. 
   - The read accesses example using the non-unique sorted secondary keys and that includes the first read after table population should be slower than the accesses that excludes the first read.
   - The read access on the standard table using the primary table key should be significantly slower.

Expand the following collapsible section for example code. To try it out, create a demo class named `zcl_demo_abap`, or reuse it if it already exists. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. The example is set up to display output in the console.


<details>
  <summary>🟢 Click to expand for example code</summary>
  <!-- -->

<br>


**Class setup**

- Defines a 10-component structure `s` (all `c LENGTH 10`) as the line type for all internal tables
- Declares 4 standard tables from that type, each with a different key configuration:
  - `it_std_nu_pr_key`: non-unique primary key (with 5 key components)
  - `it_std_nu_so_sk`: non-unique sorted secondary key (with 5 key components)
  - `it_std_uni_so_sk`: unique sorted secondary key (with 5 key components)
  - `it_std_hash_sk`: unique hashed secondary key (with 5 key components)
- `itab_content` holds 10000 pre-filled rows used as the data source for all read tables
- `keys` holds a number of randomized lookup values; `batch_ranges` holds a number of corresponding index ranges of 5 rows each (for the insert batches)
- `t_table_info` drives the benchmark loop: each entry holds method name, access/key-type enums, operations count, and description; results are written back into it
- Two enums (`enum_access`, `enum_key_type`) classify each benchmark entry for filtered output sections

**Runtime measurement**

- Individual methods contain READ TABLE statements, intended to show specific read operations
- Each method loops over the predefined number of keys/ranges internally
- One loop represents one batch (i.e. one batch includes a predefined number of operations)
- Timestamps are retrieved before and after the method calls using `utclong_current( )`.
- `cl_abap_utclong=>diff` converts the delta of the two timestamps to seconds and appends it to `runtime_tab`
- This is repeated 5 times to have a more balanced result. 
- After the batch runs, `runtime_tab` is sorted and the median value is retrieved- 
- The final runtime value is calculated to get the value in microseconds.
- The baseline, i.e. an empty loop, is measured the same way upfront to show the pure loop overhead for orientation. 


<br>



```abap
"! <p class="shorttext"><strong>Update Behavior and Performance</strong><br/>
"! ABAP cheat sheet example class</p>
"!
"! <h2>Note</h2>
"! <ul><li>The example is for exploration, experimentation, and demonstration. It is not intended for accurate
"! runtime or performance testing and is not a suitable method for such purposes. Due to its simplified nature,
"! results may vary and not be entirely accurate, even across multiple runs.</li>
"! <li>Note the disclaimer in the ABAP cheat sheet repository.</li></ul>
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.

  PRIVATE SECTION.
    TYPES:
      BEGIN OF ENUM enum_access,
        primary_nonuni_key_read,
        primary_nonuni_key_insert,
        sec_sorted_nu_read_lazy_incl,
        sec_sorted_nu_read_lazy_excl,
        sec_sorted_uni_key_read,
        sec_hashed_uni_key_read,
        secondary_key_insert,
      END OF ENUM enum_access.

    TYPES:
      BEGIN OF ENUM enum_key_type,
        primary_non_unique,
        sec_non_unique_sorted,
        sec_unique_sorted,
        sec_unique_hashed,
      END OF ENUM enum_key_type.

    TYPES:
      BEGIN OF s,
        comp1  TYPE c LENGTH 10,
        comp2  TYPE c LENGTH 10,
        comp3  TYPE c LENGTH 10,
        comp4  TYPE c LENGTH 10,
        comp5  TYPE c LENGTH 10,
        comp6  TYPE c LENGTH 10,
        comp7  TYPE c LENGTH 10,
        comp8  TYPE c LENGTH 10,
        comp9  TYPE c LENGTH 10,
        comp10 TYPE c LENGTH 10,
      END OF s.

    TYPES key_char TYPE c LENGTH 10.

    TYPES:
      BEGIN OF s_batch_range,
        batch_from TYPE i,
        batch_to   TYPE i,
      END OF s_batch_range.

    TYPES:
      BEGIN OF s_table_info,
        method_name           TYPE string,
        median_runtime_per_op TYPE decfloat34,
        relative_to_min       TYPE decfloat34,
        access                TYPE enum_access,
        key_type              TYPE enum_key_type,
        ops                   TYPE i,
        description           TYPE string,
      END OF s_table_info,
      tt_table_info TYPE STANDARD TABLE OF s_table_info WITH EMPTY KEY.

    METHODS:
      baseline_loop_only,
      read_std_nuk_primary_key,
      insert_std_nuk_primary_key,
      read_std_nu_so_sk_lazy_incl,
      read_std_nu_so_sk_lazy_excl,
      read_std_uk_sorted_sk,
      read_std_uk_hashed_sk,
      insert_std_nuk_sorted_sk,
      insert_std_uk_sorted_sk,
      insert_std_uk_hashed_sk,
      prepare IMPORTING table_info TYPE s_table_info,
      build_keys,
      store_runtime IMPORTING high TYPE utclong
                              low  TYPE utclong,
      get_median_runtime RETURNING VALUE(median_runtime) TYPE decfloat34,
      write_section      IMPORTING out  TYPE REF TO if_oo_adt_classrun_out
                                   text TYPE string.

    DATA itab_content     TYPE TABLE OF s WITH EMPTY KEY.
    DATA it_std_nu_pr_key TYPE        TABLE OF s WITH NON-UNIQUE KEY primary_key COMPONENTS comp1 comp2 comp3 comp4 comp5.
    DATA it_std_nu_so_sk  TYPE        TABLE OF s WITH EMPTY KEY
                                                 WITH NON-UNIQUE SORTED KEY nu_so  COMPONENTS comp1 comp2 comp3 comp4 comp5.
    DATA it_std_uni_so_sk TYPE        TABLE OF s WITH EMPTY KEY
                                                 WITH UNIQUE SORTED KEY     uni_so COMPONENTS comp1 comp2 comp3 comp4 comp5.
    DATA it_std_hash_sk   TYPE        TABLE OF s WITH EMPTY KEY
                                                 WITH UNIQUE HASHED KEY     hak    COMPONENTS comp1 comp2 comp3 comp4 comp5.
    DATA runtime_tab      TYPE TABLE OF decfloat34     WITH EMPTY KEY.
    DATA keys             TYPE TABLE OF key_char        WITH EMPTY KEY.
    DATA batch_ranges     TYPE TABLE OF s_batch_range   WITH EMPTY KEY.
    DATA t_table_info     TYPE tt_table_info.

    CONSTANTS: table_lines TYPE i VALUE 10000,
               reads       TYPE i VALUE 5000,
               repetitions TYPE i VALUE 5.

    METHODS relative_to_min_calc CHANGING tab TYPE tt_table_info.

ENDCLASS.


CLASS zcl_demo_abap IMPLEMENTATION.

  METHOD if_oo_adt_classrun~main.
    DATA key TYPE key_char.
    DO table_lines TIMES.
      key = sy-index.
      INSERT VALUE s( comp1 = key comp2 = key comp3 = key comp4 = key comp5 = key
                      comp6 = key comp7 = key comp8 = key comp9 = key comp10 = key )
             INTO TABLE itab_content.
    ENDDO.

    build_keys( ).

    DO repetitions TIMES.
      DATA(ts_base) = utclong_current( ).
      baseline_loop_only( ).
      store_runtime( high = utclong_current( ) low = ts_base ).
    ENDDO.
    DATA(loop_overhead_us) = round( val = get_median_runtime( ) / reads * 1000000 dec = 4 ).

    t_table_info = VALUE #(
      ( method_name = `read_std_nuk_primary_key`
        access = primary_nonuni_key_read   key_type = primary_non_unique ops = reads
        description = `Read from standard table using non-unique primary key (5 components)` )
      ( method_name = `insert_std_nuk_primary_key`
        access = primary_nonuni_key_insert key_type = primary_non_unique ops = reads
        description = `Insert 5 lines at a time into standard table with non-unique primary key (5 components)` )
      ( method_name = `read_std_nu_so_sk_lazy_incl`
        access = sec_sorted_nu_read_lazy_incl key_type = sec_non_unique_sorted ops = reads
        description = `Read from standard table using non-unique sorted secondary key (lazy update cost included)` )
      ( method_name = `read_std_nu_so_sk_lazy_excl`
        access = sec_sorted_nu_read_lazy_excl key_type = sec_non_unique_sorted ops = reads
        description = `Read from standard table using non-unique sorted secondary key (lazy update cost excluded)` )
      ( method_name = `read_std_uk_sorted_sk`
        access = sec_sorted_uni_key_read   key_type = sec_unique_sorted     ops = reads
        description = `Read from standard table using unique sorted secondary key` )
      ( method_name = `read_std_uk_hashed_sk`
        access = sec_hashed_uni_key_read   key_type = sec_unique_hashed     ops = reads
        description = `Read from standard table using unique hashed secondary key` )
      ( method_name = `insert_std_nuk_sorted_sk`
        access = secondary_key_insert key_type = sec_non_unique_sorted ops = reads
        description = `Insert 5 lines at a time into standard table with non-unique sorted secondary key` )
      ( method_name = `insert_std_uk_sorted_sk`
        access = secondary_key_insert key_type = sec_unique_sorted     ops = reads
        description = `Insert 5 lines at a time into standard table with unique sorted secondary key` )
      ( method_name = `insert_std_uk_hashed_sk`
        access = secondary_key_insert key_type = sec_unique_hashed     ops = reads
        description = `Insert 5 lines at a time into standard table with unique hashed secondary key` )
    ).

    LOOP AT t_table_info REFERENCE INTO DATA(info).
      info->method_name = to_upper( info->method_name ).
      DO repetitions TIMES.
        prepare( info->* ).
        DATA(ts1) = utclong_current( ).
        CALL METHOD (info->method_name).
        store_runtime( high = utclong_current( ) low = ts1 ).
      ENDDO.
      info->median_runtime_per_op = round( val = get_median_runtime( ) / info->ops * 1000000 dec = 4 ).
    ENDLOOP.

    write_section( out = out text = `Results sorted by runtime (median of 5 batches, microseconds per operation)` ).
    out->write( |Note: Loop overhead per read without table access (for orientation): { loop_overhead_us } microseconds| ).
    out->write( |\n| ).
    out->write( |\n| ).
    relative_to_min_calc( CHANGING tab = t_table_info ).
    out->write( t_table_info ).

    write_section( out = out text = `Multiple reads on internal tables using non-unique keys` ).
    out->write( `Note: The lazy_incl variant includes the cost of the first-read secondary key index build (amortized across 1000 reads per batch). The lazy_excl variant pre-builds the index before measurement starts, excluding that cost.` ).
    out->write( |\n| ).
    out->write( |\n| ).
    DATA(t_table_info_filtered) = VALUE tt_table_info( FOR line IN t_table_info
                                     WHERE ( access = primary_nonuni_key_read
                                          OR access = sec_sorted_nu_read_lazy_incl
                                          OR access = sec_sorted_nu_read_lazy_excl )
                                     ( line ) ).
    relative_to_min_calc( CHANGING tab = t_table_info_filtered ).
    out->write( t_table_info_filtered ).


    write_section( out = out text = `Multiple insertions into an internal table` ).
    out->write( `Note: The table includes the result for the insertion into a standard table using the primary table key, which is explicitly declared as non-unique (5 components).` ).
    out->write( |\n| ).
    out->write( |\n| ).

    t_table_info_filtered = VALUE tt_table_info( FOR line IN t_table_info
                                     WHERE ( access = primary_nonuni_key_insert
                                          OR access = secondary_key_insert )
                                     ( line ) ).
    relative_to_min_calc( CHANGING tab = t_table_info_filtered ).
    out->write( t_table_info_filtered ).

    write_section( out = out text = `Multiple reads on internal tables reflecting secondary table key variants` ).
    out->write( `Note: Primary table key access with a standard table is included to demonstrate optimized vs. non-optimized access to standard tables.` ).
    out->write( |\n| ).
    out->write( |\n| ).

    t_table_info_filtered = VALUE tt_table_info( FOR line IN t_table_info
                                     WHERE ( access = primary_nonuni_key_read
                                          OR access = sec_sorted_nu_read_lazy_incl
                                          OR access = sec_sorted_nu_read_lazy_excl
                                          OR access = sec_sorted_uni_key_read
                                          OR access = sec_hashed_uni_key_read )
                                     ( line ) ).
    relative_to_min_calc( CHANGING tab = t_table_info_filtered ).
    out->write( t_table_info_filtered ).
  ENDMETHOD.

  METHOD build_keys.
    DATA(gap) = table_lines DIV reads.
    DATA pool TYPE STANDARD TABLE OF i WITH EMPTY KEY.
    DO reads TIMES.
      APPEND ( sy-index - 1 ) * gap + 1 TO pool.
    ENDDO.

    DATA(rng) = cl_abap_random_int=>create( seed = 42 min = 1 max = reads ).
    DATA(swaps) = reads * 2.
    DO swaps TIMES.
      DATA(i) = rng->get_next( ).
      DATA(j) = rng->get_next( ).
      DATA(tmp) = pool[ i ].
      pool[ i ] = pool[ j ].
      pool[ j ] = tmp.
    ENDDO.

    DATA key TYPE key_char.
    DO reads TIMES.
      key = pool[ sy-index ].
      APPEND key TO keys.
      APPEND VALUE s_batch_range( batch_from = ( sy-index - 1 ) * 5 + 1
                                  batch_to   = sy-index * 5 ) TO batch_ranges.
    ENDDO.
  ENDMETHOD.

  METHOD prepare.
    FREE: it_std_nu_pr_key, it_std_nu_so_sk, it_std_uni_so_sk, it_std_hash_sk.
    CASE table_info-access.
      WHEN primary_nonuni_key_read
        OR sec_sorted_nu_read_lazy_incl
        OR sec_sorted_nu_read_lazy_excl
        OR sec_sorted_uni_key_read
        OR sec_hashed_uni_key_read.
        it_std_nu_pr_key = itab_content.
        it_std_nu_so_sk  = itab_content.
        it_std_uni_so_sk = itab_content.
        it_std_hash_sk   = itab_content.
        IF table_info-access = sec_sorted_nu_read_lazy_excl.
          READ TABLE it_std_nu_so_sk TRANSPORTING NO FIELDS
            WITH TABLE KEY nu_so COMPONENTS comp1 = keys[ 1 ] comp2 = keys[ 1 ]
                                            comp3 = keys[ 1 ] comp4 = keys[ 1 ] comp5 = keys[ 1 ].
        ENDIF.
    ENDCASE.
  ENDMETHOD.

  METHOD store_runtime.
    cl_abap_utclong=>diff( EXPORTING high = high low = low IMPORTING seconds = DATA(seconds) ).
    APPEND seconds TO runtime_tab.
  ENDMETHOD.

  METHOD get_median_runtime.
    SORT runtime_tab BY table_line ASCENDING.
    median_runtime = runtime_tab[ ( lines( runtime_tab ) + 1 ) DIV 2 ].
    CLEAR runtime_tab.
  ENDMETHOD.

  METHOD write_section.
    out->write( |\n| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |*& { text }| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |\n| ).
  ENDMETHOD.

  METHOD read_std_nuk_primary_key.
    LOOP AT keys INTO DATA(idx_char).
      READ TABLE it_std_nu_pr_key TRANSPORTING NO FIELDS
        WITH TABLE KEY primary_key COMPONENTS comp1 = idx_char comp2 = idx_char comp3 = idx_char comp4 = idx_char comp5 = idx_char.
    ENDLOOP.
  ENDMETHOD.

  METHOD insert_std_nuk_primary_key.
    LOOP AT batch_ranges INTO DATA(range).
      INSERT LINES OF itab_content FROM range-batch_from TO range-batch_to INTO TABLE it_std_nu_pr_key.
    ENDLOOP.
  ENDMETHOD.

  METHOD read_std_nu_so_sk_lazy_incl.
    LOOP AT keys INTO DATA(idx_char).
      READ TABLE it_std_nu_so_sk TRANSPORTING NO FIELDS
        WITH TABLE KEY nu_so COMPONENTS comp1 = idx_char comp2 = idx_char comp3 = idx_char comp4 = idx_char comp5 = idx_char.
    ENDLOOP.
  ENDMETHOD.

  METHOD read_std_nu_so_sk_lazy_excl.
    LOOP AT keys INTO DATA(idx_char).
      READ TABLE it_std_nu_so_sk TRANSPORTING NO FIELDS
        WITH TABLE KEY nu_so COMPONENTS comp1 = idx_char comp2 = idx_char comp3 = idx_char comp4 = idx_char comp5 = idx_char.
    ENDLOOP.
  ENDMETHOD.

  METHOD read_std_uk_sorted_sk.
    LOOP AT keys INTO DATA(idx_char).
      READ TABLE it_std_uni_so_sk TRANSPORTING NO FIELDS
        WITH TABLE KEY uni_so COMPONENTS comp1 = idx_char comp2 = idx_char comp3 = idx_char comp4 = idx_char comp5 = idx_char.
    ENDLOOP.
  ENDMETHOD.

  METHOD read_std_uk_hashed_sk.
    LOOP AT keys INTO DATA(idx_char).
      READ TABLE it_std_hash_sk TRANSPORTING NO FIELDS
        WITH TABLE KEY hak COMPONENTS comp1 = idx_char comp2 = idx_char comp3 = idx_char comp4 = idx_char comp5 = idx_char.
    ENDLOOP.
  ENDMETHOD.

  METHOD insert_std_nuk_sorted_sk.
    LOOP AT batch_ranges INTO DATA(range).
      INSERT LINES OF itab_content FROM range-batch_from TO range-batch_to INTO TABLE it_std_nu_so_sk.
    ENDLOOP.
  ENDMETHOD.

  METHOD insert_std_uk_sorted_sk.
    LOOP AT batch_ranges INTO DATA(range).
      INSERT LINES OF itab_content FROM range-batch_from TO range-batch_to INTO TABLE it_std_uni_so_sk.
    ENDLOOP.
  ENDMETHOD.

  METHOD insert_std_uk_hashed_sk.
    LOOP AT batch_ranges INTO DATA(range).
      INSERT LINES OF itab_content FROM range-batch_from TO range-batch_to INTO TABLE it_std_hash_sk.
    ENDLOOP.
  ENDMETHOD.

  METHOD baseline_loop_only.
    LOOP AT keys INTO DATA(idx_char).
    ENDLOOP.
  ENDMETHOD.

  METHOD relative_to_min_calc.

    IF tab IS INITIAL.
      RETURN.
    ENDIF.

    SORT tab BY median_runtime_per_op ASCENDING.

    DATA(min_runtime) = tab[ 1 ]-median_runtime_per_op.
    LOOP AT tab REFERENCE INTO DATA(item).
      item->relative_to_min = round( val = item->median_runtime_per_op / min_runtime dec = 2 ).
    ENDLOOP.

  ENDMETHOD.

ENDCLASS.
```

</details>

<p align="right"><a href="#top">⬆️ back to top</a></p>

#### Improving Read Performance with Secondary Table Keys

- Consider a scenario where you have a standard internal table that you access frequently using the primary table key or a free key. The table is declared without a secondary key. 
- In both cases, the read performance using the primary or empty key is slow because these accesses are not optimized in standard tables.
- You can add a secondary key to optimize access and improve read performance.
- The following example creates demo standard tables with:  
  - Empty key
  - Non-unique primary table key
  - Non-unique sorted secondary table key
  - Unique sorted secondary table key
  - Unique hashed secondary table key
- All tables are populated with many table lines. Then, in a `DO` loop, multiple reads are performed on the internal tables to evaluate the runtime. The example output should reflect significant differences.

> [!NOTE] 
> This example is for [exploration, experimentation, and demonstration](./README.md#%EF%B8%8F-disclaimer). It is not intended for accurate runtime or performance testing and is not a suitable method for such purposes. Due to its simplified nature, results may vary and not be entirely accurate, even across multiple runs. It is similarly set up as the example in section _Exploring Read Access Performance with Internal Tables_. Check more information regarding the setup and, particularly, the disclaimer regarding the runtime measurement there.

To try the example out, create a demo class named `zcl_demo_abap`. If it already exists, reuse it. Otherwise, create a new class with a different name. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. The example is set up to display the results in the console.


<br>

<details>
  <summary>🟢 Click to expand for example code</summary>
  <!-- -->

**Example description**

- Demonstrates how the choice of table key type affects read performance on ABAP standard internal tables
- Compares five access strategies: free key (linear search), non-unique primary key, non-unique sorted secondary key, unique sorted secondary key, and unique hashed secondary key
- Note the update behavior for non-unique sorted secondary keys. See the previous section. The example also includes the differentiation, affecting access time.
- Standard tables are populated with a predefined number of table lines.
- A randomized pool of a predefined number of read keys is generated.
- For each access variant, 5 repetitions of a predefined number of reads is performed per batch.
- The runtime is calculated by retrieving timestamps and the delta value. The median runtime value is taken as result.
- Additionally, a baseline loop (without table access) is measured just for orientation. It should give a rough value for the runtime consumed by the loop iterations.
- As a result, a table is output with information. It is sorted by ascending runtime, showing for each variant:
  - Median runtime per operation (in microseconds)
  - The relative factor compared to the fastest variant (1.00 = fastest), i.e. a ratio showing how many times slower each variant is compared to the fastest
  - Access type and description
- Expected result: 
  - Empty key and non-unique primary table key: table access not optimized, should show considerably slower access times than the other examples
  - Unique hashed secondary table key: Should show the fastest access
  - The other secondary table keys should demonstrate optimized access. 
  - The example with the non-unique sorted secondary table key that includes the lazy update should show the additional runtime costs.  
  

<br>

```abap
"! <p class="shorttext"><strong>Improving Read Performance with Secondary Table Keys</strong><br/>
"! ABAP cheat sheet example class</p>
"!
"! <h2>Note</h2>
"! <ul><li>The example is for exploration, experimentation, and demonstration. It is not intended for accurate
"! runtime or performance testing and is not a suitable method for such purposes. Due to its simplified nature,
"! results may vary and not be entirely accurate, even across multiple runs.</li>
"! <li>Note the disclaimer in the ABAP cheat sheet repository.</li></ul>
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.

  PRIVATE SECTION.
    TYPES:
      BEGIN OF ENUM enum_read_access,
        free_key,
        primary_non_uni_key,
        sec_nu_sk_lazy_incl,
        sec_nu_sk_lazy_excl,
        sec_uni_sorted_key,
        sec_uni_hashed_key,
      END OF ENUM enum_read_access.

    TYPES:
      BEGIN OF demo_struc,
        comp1 TYPE i,
        comp2 TYPE i,
        comp3 TYPE i,
        comp4 TYPE i,
        comp5 TYPE i,
        comp6 TYPE i,
        comp7 TYPE i,
      END OF demo_struc.

    TYPES:
      BEGIN OF s_table_info,
        method_name           TYPE string,
        median_runtime_per_op TYPE decfloat34,
        relative_to_min       TYPE decfloat34,
        access                TYPE enum_read_access,
        ops                   TYPE i,
        description           TYPE string,
      END OF s_table_info,
      tt_table_info TYPE STANDARD TABLE OF s_table_info WITH EMPTY KEY.

    METHODS:
      baseline_loop_only,
      read_free_key,
      read_primary_key,
      read_sec_key_lazy_incl,
      read_sec_key_lazy_excl,
      read_uni_sorted_sk,
      read_uni_hashed_sk,
      prepare,
      build_keys,
      store_runtime IMPORTING high TYPE utclong
                              low  TYPE utclong,
      get_median_runtime RETURNING VALUE(median_runtime) TYPE decfloat34,
      write_section      IMPORTING out  TYPE REF TO if_oo_adt_classrun_out
                                   text TYPE string.

    DATA itab_content         TYPE TABLE OF demo_struc WITH EMPTY KEY.
    DATA itab_empty_key       TYPE TABLE OF demo_struc WITH EMPTY KEY.
    DATA itab_w_primary_key   TYPE TABLE OF demo_struc WITH NON-UNIQUE KEY comp1 comp2 comp3.
    DATA itab_w_secondary_key TYPE TABLE OF demo_struc WITH EMPTY KEY
                                                       WITH NON-UNIQUE SORTED KEY sk  COMPONENTS comp1 comp2 comp3.
    DATA itab_w_sk_excl       TYPE TABLE OF demo_struc WITH EMPTY KEY
                                                       WITH NON-UNIQUE SORTED KEY sk  COMPONENTS comp1 comp2 comp3.
    DATA itab_w_uni_so_sk     TYPE TABLE OF demo_struc WITH EMPTY KEY
                                                       WITH UNIQUE SORTED KEY     usk COMPONENTS comp1 comp2 comp3.
    DATA itab_w_uni_hk        TYPE TABLE OF demo_struc WITH EMPTY KEY
                                                       WITH UNIQUE HASHED KEY     uhk COMPONENTS comp1 comp2 comp3.
    DATA runtime_tab  TYPE TABLE OF decfloat34 WITH EMPTY KEY.
    DATA keys         TYPE TABLE OF i            WITH EMPTY KEY.
    DATA t_table_info TYPE tt_table_info.

    CONSTANTS: table_lines TYPE i VALUE 10000,
               reads       TYPE i VALUE 5000,
               repetitions TYPE i VALUE 5.

ENDCLASS.


CLASS zcl_demo_abap IMPLEMENTATION.

  METHOD if_oo_adt_classrun~main.
    DO table_lines TIMES.
      INSERT VALUE demo_struc( comp1 = sy-index comp2 = sy-index comp3 = sy-index
                               comp4 = sy-index comp5 = sy-index comp6 = sy-index comp7 = sy-index )
             INTO TABLE itab_content.
    ENDDO.

    build_keys( ).

    DO repetitions TIMES.
      DATA(ts_base) = utclong_current( ).
      baseline_loop_only( ).
      store_runtime( high = utclong_current( ) low = ts_base ).
    ENDDO.
    DATA(loop_overhead_us) = round( val = get_median_runtime( ) / reads * 1000000 dec = 4 ).

    t_table_info = VALUE #(
      ( method_name = `read_free_key`
        access = free_key          ops = reads
        description = `Read from standard table with empty key using a free key (components correspond to key components of other examples)` )
      ( method_name = `read_primary_key`
        access = primary_non_uni_key        ops = reads
        description = `Read from standard table using non-unique primary key` )
      ( method_name = `read_sec_key_lazy_incl`
        access = sec_nu_sk_lazy_incl     ops = reads
        description = `Read using non-unique sorted secondary key (includes lazy update in the measurement)` )
      ( method_name = `read_sec_key_lazy_excl`
        access = sec_nu_sk_lazy_excl     ops = reads
        description = `Read using non-unique sorted secondary key (excludes lazy update in the measurement)` )
      ( method_name = `read_uni_sorted_sk`
        access = sec_uni_sorted_key      ops = reads
        description = `Read from standard table using unique sorted secondary key` )
      ( method_name = `read_uni_hashed_sk`
        access = sec_uni_hashed_key     ops = reads
        description = `Read from standard table using unique hashed secondary key` )
    ).

    LOOP AT t_table_info REFERENCE INTO DATA(info).
      info->method_name = to_upper( info->method_name ).
      DO repetitions TIMES.
        prepare( ).
        DATA(ts1) = utclong_current( ).
        CALL METHOD (info->method_name).
        store_runtime( high = utclong_current( ) low = ts1 ).
      ENDDO.
      info->median_runtime_per_op = round( val = get_median_runtime( ) / info->ops * 1000000 dec = 4 ).
    ENDLOOP.

    SORT t_table_info BY median_runtime_per_op ASCENDING.

    DATA(min_runtime) = t_table_info[ 1 ]-median_runtime_per_op.
    LOOP AT t_table_info REFERENCE INTO DATA(item).
      item->relative_to_min = round( val = item->median_runtime_per_op / min_runtime dec = 2 ).
    ENDLOOP.

    write_section( out = out text = `Results sorted by runtime (median of 5 batches, microseconds per operation)` ).
    out->write( `Note:` ).
    out->write( |- Loop overhead per read without table access (for orientation): { loop_overhead_us } microseconds| ).
    out->write( `- *lazy_incl includes the first read cost of building the non-unique sorted secondary key index. *lazy_excl pre-builds the index before timing starts, excluding that cost.` ).
    out->write( |\n| ).
    out->write( |\n| ).
    out->write( t_table_info ).
  ENDMETHOD.

  METHOD build_keys.
    DATA(gap) = table_lines DIV reads.
    DATA pool TYPE STANDARD TABLE OF i WITH EMPTY KEY.
    DO reads TIMES.
      APPEND ( sy-index - 1 ) * gap + 1 TO pool.
    ENDDO.

    DATA(rng) = cl_abap_random_int=>create( seed = 42 min = 1 max = reads ).
    DATA(swaps) = reads * 2.
    DO swaps TIMES.
      DATA(i) = rng->get_next( ).
      DATA(j) = rng->get_next( ).
      DATA(tmp) = pool[ i ].
      pool[ i ] = pool[ j ].
      pool[ j ] = tmp.
    ENDDO.

    DO reads TIMES.
      APPEND pool[ sy-index ] TO keys.
    ENDDO.
  ENDMETHOD.

  METHOD prepare.
    FREE: itab_empty_key, itab_w_primary_key, itab_w_secondary_key, itab_w_sk_excl, itab_w_uni_so_sk, itab_w_uni_hk.
    itab_empty_key       = itab_content.
    itab_w_primary_key   = itab_content.
    itab_w_secondary_key = itab_content.
    itab_w_sk_excl       = itab_content.
    itab_w_uni_so_sk     = itab_content.
    itab_w_uni_hk        = itab_content.
    READ TABLE itab_w_sk_excl TRANSPORTING NO FIELDS WITH TABLE KEY sk COMPONENTS comp1 = 1 comp2 = 1 comp3 = 1.
  ENDMETHOD.

  METHOD store_runtime.
    cl_abap_utclong=>diff( EXPORTING high = high low = low IMPORTING seconds = DATA(seconds) ).
    APPEND seconds TO runtime_tab.
  ENDMETHOD.

  METHOD get_median_runtime.
    SORT runtime_tab BY table_line ASCENDING.
    median_runtime = runtime_tab[ ( lines( runtime_tab ) + 1 ) DIV 2 ].
    CLEAR runtime_tab.
  ENDMETHOD.

  METHOD write_section.
    out->write( |\n| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |*& { text }| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |\n| ).
  ENDMETHOD.

  METHOD read_free_key.
    LOOP AT keys INTO DATA(key_i).
      READ TABLE itab_empty_key TRANSPORTING NO FIELDS
        WITH KEY comp1 = key_i comp2 = key_i comp3 = key_i.
    ENDLOOP.
  ENDMETHOD.

  METHOD read_primary_key.
    LOOP AT keys INTO DATA(key_i).
      READ TABLE itab_w_primary_key TRANSPORTING NO FIELDS
        WITH TABLE KEY comp1 = key_i comp2 = key_i comp3 = key_i.
    ENDLOOP.
  ENDMETHOD.

  METHOD read_sec_key_lazy_incl.
    LOOP AT keys INTO DATA(key_i).
      READ TABLE itab_w_secondary_key TRANSPORTING NO FIELDS
        WITH TABLE KEY sk COMPONENTS comp1 = key_i comp2 = key_i comp3 = key_i.
    ENDLOOP.
  ENDMETHOD.

  METHOD read_sec_key_lazy_excl.
    LOOP AT keys INTO DATA(key_i).
      READ TABLE itab_w_sk_excl TRANSPORTING NO FIELDS
        WITH TABLE KEY sk COMPONENTS comp1 = key_i comp2 = key_i comp3 = key_i.
    ENDLOOP.
  ENDMETHOD.

  METHOD read_uni_sorted_sk.
    LOOP AT keys INTO DATA(key_i).
      READ TABLE itab_w_uni_so_sk TRANSPORTING NO FIELDS
        WITH TABLE KEY usk COMPONENTS comp1 = key_i comp2 = key_i comp3 = key_i.
    ENDLOOP.
  ENDMETHOD.

  METHOD read_uni_hashed_sk.
    LOOP AT keys INTO DATA(key_i).
      READ TABLE itab_w_uni_hk TRANSPORTING NO FIELDS
        WITH TABLE KEY uhk COMPONENTS comp1 = key_i comp2 = key_i comp3 = key_i.
    ENDLOOP.
  ENDMETHOD.

  METHOD baseline_loop_only.
    LOOP AT keys INTO DATA(key_i).
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.
```

</details>   

<p align="right"><a href="#top">⬆️ back to top</a></p>

#### Table Type Definitions Using WITH[OUT] FURTHER SECONDARY KEYS

The following code snippet illustrates the additions `WITH FURTHER SECONDARY KEYS` and `WITHOUT FURTHER SECONDARY KEYS` to table type definitions. In the first case, the table type may include additional secondary keys. In the second case, it cannot. Find more information [here](https://help.sap.com/docs/abap-cloud/abap-keyword/types-tabkeys).


```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.

  PROTECTED SECTION.
  PRIVATE SECTION.
    TYPES ty_tab_w_sk TYPE SORTED TABLE OF zdemo_abap_carr
                   WITH UNIQUE KEY carrid
                   WITH FURTHER SECONDARY KEYS.

    METHODS meth_w_sk_tab IMPORTING it TYPE ty_tab_w_sk.

    TYPES ty_tab_wo_sk TYPE SORTED TABLE OF zdemo_abap_carr
                   WITH UNIQUE KEY carrid
                   WITHOUT FURTHER SECONDARY KEYS.

    METHODS meth_wo_sk_tab IMPORTING it TYPE ty_tab_wo_sk.
ENDCLASS.


CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.

    DATA itab TYPE SORTED TABLE OF zdemo_abap_carr
               WITH UNIQUE KEY carrid
               WITH NON-UNIQUE SORTED KEY sk COMPONENTS carrname.

    "Method whose importing parameter is specified with
    "WITH FURTHER SECONDARY KEYS
    meth_w_sk_tab( itab ).

    "Method whose importing parameter is specified with
    "WITHOUT FURTHER SECONDARY KEYS
    "The method call will show a syntax error. The internal table
    "defined with a secondary table key cannot be passed.
    "meth_wo_sk_tab( itab ).

    "Assigning the internal table with secondary table key
    "to a field symbol and passing it to the method.
    FIELD-SYMBOLS <tab> TYPE ANY TABLE.
    ASSIGN itab TO <tab>.

    meth_w_sk_tab( <tab> ).

    TRY.
        "No syntax error shown for the generic type of the
        "field symbol. However, an exception will be raised
        "because of the wrong parameter type.
        meth_wo_sk_tab( <tab> ).
      CATCH cx_sy_dyn_call_illegal_type INTO DATA(error).
        out->write( error->get_text( ) ).
    ENDTRY.

  ENDMETHOD.

  METHOD meth_w_sk_tab.
    ...
  ENDMETHOD.

  METHOD meth_wo_sk_tab.
    ...
  ENDMETHOD.

ENDCLASS.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>


### Exploring Read Access Performance with Internal Tables

- The following example explores the performance of read accesses to different kinds of internal tables (standard, sorted, hashed tables, with and without secondary table keys). It covers a selection of read access patterns and tries to visualize relative differences between them in a simplified and self-contained way.
- The demonstration example includes:
  - Primary and secondary table index access on standard, sorted, and hashed tables
  - Primary table key access with single and multiple key components; full key, partial left-aligned key, and partial non-left-aligned key
  - Secondary table key access: non-unique sorted secondary key, unique sorted secondary key, unique hashed secondary key; the lazy update behavior of non-unique sorted secondary keys is demonstrated by including reads with and without the first read after table population (which triggers the lazy update)
  - Free key access, including free keys that match the full primary key or a left-aligned partial key of sorted tables (where the runtime can optimize the access) and free keys that cannot optimize table access
  - Free key access on standard tables and the `BINARY SEARCH` addition: sorting once before all reads, sorting before each read (as anti pattern), and measuring reads with a pre-sorted table where the `SORT` is excluded from timing
  - Static and dynamic key specifications
  - A separate series that runs the same four access patterns (index, linear search, binary search, hash) against three different table sizes to show how runtime scales


> [!IMPORTANT]
> This example:
> - Is for [exploration, experimentation, and demonstration](./README.md#%EF%B8%8F-disclaimer) purposes only. It is not suitable for accurate runtime or performance measurement (see the notes in the *ABAP Performance Notes* cheat sheet). Various factors (such as system, environment, system load, etc.) can influence the runtime of an ABAP program, so that results may vary and may not be entirely accurate, even across multiple runs. The displayed results may not always accurately reflect the performance-related notes from the cheat sheet. Small differences between (fast) accesses must not be used to rank those accesses precisely.
> - Aims to illustrate general table access performance aspects, and highlight the described behavior and potential pitfalls related to table access using a fairly unrealistic, intentionally exaggerated, non-representative example. Note that the runtime evaluation addresses the use case of a large internal table that is filled once and frequently read using various access methods. This example deliberately ignores other scenarios, such as handling smaller internal tables or frequent table changes. You may want to adjust the values (for example, table size, number of accesses) and may find negligible performance differences, for example, when dealing with fairly small (standard) tables and key access. 
> - Is intended to emphasize the importance of choosing the appropriate table category, key specification, and access pattern for a given use case.
> - Does not represent best practices regarding performance testing and is not a substitute or role model for profiling real applications with realistic data and workloads.


Despite the previously mentioned disclaimer, the results should reveal the following aspects:

- **Index access**
  - Is the fastest access type. Both primary and secondary table index provide direct positional access without searching.
  - Is available for standard and sorted tables via the primary table index. Hashed tables have no primary table index, but index access can be enabled for them via  sorted secondary table keys.
  - Runtime does not grow with table size: the position is already known, so no search is performed.

- **Hashed table key access**
  - Is the fastest key-based access type due to a hash algorithm mapping the keys, so the runtime is fairly constant regardless of table size.
  - Requires the full primary key to be specified. A partial key specification triggers a linear search instead.

- **Sorted table key access**
  - Uses a binary search for full primary table key access and for partial left-aligned primary table key access. That is, the specified components are the leading components of the key without gaps. Assume a key contains the components a, b, and c. Specifying a and b represents a gap-free, left-aligned primary table key, whereas specifying b and c is not left-aligned, and therefore table access is not optimized. Non-left-aligned partial key specifications trigger a linear search.
  - Is considerably faster than a linear search. Runtime grows logarithmically with table size.

- **Primary table key access in standard tables**
  - Uses a linear search, which is the slowest key-based access type. 
  - Runtime grows linearly with table size. 

- **Secondary table key access**
  - Enables optimized access for all table categories
  - In doing so, also standard tables can be enriched with an optimized table key access, for example, adding a hashed secondary table key to a standard table allows hash-based access without changing the table category.
  - Non-unique sorted secondary keys update lazily, i. e. the secondary index is built on the first access after the table was populated. Some examples reflect this extra runtime cost by including and not including the first read in the measurement.
  - Unique secondary keys (sorted and hashed) update immediately on every table change.

- **Free key access**
  - Is generally a linear search unless the specified components allow optimized access to a table:
    - For sorted tables: full primary key components, or left-aligned partial primary key components
    - For hashed tables: all primary key components
  - The example includes the use of the `BINARY SEARCH` addition in combination with reads on a standard table. It is an older approach to optimized table access with free keys for standard tables. However, it requires the table to be sorted by the search key. See the notes in the `BINARY SEARCH` section. The use of secondary table keys is recommended instead. Examples are included in the class for demonstration purposes.

- **Dynamic key specifications**
  - Add runtime overhead for key parsing and evaluation. 
  - The extra cost compared with the equivalent static specification should be small but visible.

- **Read access performance when table size increases**
  - The demonstration example covers index access, sorted and hashed key access, key access on standard tables.
  - Index access and hashed key access: The runtime stays fairly constant as the table grows.
  - Sorted key access: The access is optimized, yet the runtime grows logarithmically with table size. The result should show moderate growth with the example values used, but should be visible though. You may want to change the example values.
  - Standard table key access: The access is not optimized. Linear search is performed. The result should show that runtime grows almost linearly.


To try out the example, create a demo class named `zcl_demo_abap`. If it already exists, reuse it. Otherwise, create a new class with a different name. Paste the code into it. If you choose a different class name, update the class name in the code snippet accordingly. After activation, choose *F9* in ADT to execute the class. The example is set up to display the results in the console. **It may take some time to finish and display the output.** The output shows the overall runtime measurement results, including all example read operations as well as results clustered by access kind (primary table key and index, secondary table key and index, free key, dynamic key).


<details>
  <summary>🟢 Click to expand for more information on the example</summary>
  <!-- -->

<br>

**Setup**

- The example class includes various demo internal tables. They share the same line type with seven integer components (`comp1` to `comp7`). 
  - Various standard tables with primary table keys (and also empty keys) or secondary table keys specified, some with just one, others with multiple key components
  - The same applies to various sorted and hashed tables included in the example.
- A base table is populated that feeds all examples. Every component in each row equals the row number: row 1 has all components = 1, row 5 has all components = 5, and so on. - This simplified setup allows to have one base table serve all table variants without additional preparation.
- The main demonstration examples use tables with 10000 lines. The table size series examples use tables with different sizes (up to 100000 lines).

**Notes on the runtime measurement** 

- Batch reads are used instead of single reads
  - Each example method performs a complete batch of reads in a loop - not a single read. 
  - One pair of timestamp retrievals (using _utclong_current_) wraps the entire loop. 
  - The total elapsed time is then divided by the number of reads to get the per-read number.
  - Using multiple reads tries to get balanced view on read operations.
  - In the example, the batch sizes used are implemented for the expected access speed, i.e. for the fast accesses (index, binary search, hash) 10000 reads per batch are performed, for slow accesses (linear search) 1000 reads. This is intented to keep the total runtime manageable. An anti-pattern example (using a full table sort before each read operation) only uses 50 reads per batch.
- Retrieval of median values 
   - The batch reads are performed with five repetitions also to have a balanced view on read operations.
   - Instead of the average runtime value, the median value of those five measurements represents the resulting runtime value. The example uses the median value to avoid a potentially higher average results in case of factors that affect the runtime (e.g. high system load). So, even if one of the five runs took a lot longer for whatever reason, the median value stays stable and reflects a more representative value.
- Fresh table before every batch
  - Before each of the five measured batches, all tables are cleared and re-populated from the base table. This should ensure that the table is in a known, consistent state for every repetition. It is also used to reflect the lazy update behavior of non-unique sorted secondary keys. For examples where the lazy update *should* be included in the measurement, the very first read after population - which triggers the index build - falls inside the timed batch. For examples where it *should not* be included, a single untimed read is triggered before the measurement starts.
- Table population and preparation are not included in the timing.
- The indices and key values for each batch are calculated before the timing starts so that key generation does not increase the measured time. For the key generation, see the `build_keys` method. The keys are shuffled so as not start from 1, then 2 and 3, and so on, so as not to artificially produce faster results. 
- Special preparations are included for selected examples before the actual method calls, e.g. a sort on a table is implemented.
- In the result:
  - The `RUNTIME_PER_READ_US` value represents the median batch time / reads per batch * 1000000. The unit is microseconds, rounded to 4 decimal places.  
  - `READS` represents the number of reads per batch. 
  - `LOOP_OVERHEAD_US` (which is output at the beginning) represents the per-read cost of the measurement loop itself with no table access, measured with the same approach. This is included only for  orientation. The value is not subtracted from the example values. See the `baseline_loop_only` method.
  - `RELATIVE_TO_SMALLEST` in the table size series: This value represents each table size's per-read runtime divided by the 1000-line table's per-read runtime for the same access pattern. The value for the smallest table is 1. A value of 9.8 means this table size took 9.8 times longer per read.

**Example methods**

- `baseline_loop_only`: Loops over the key list without any table access. Measures the overhead of the `LOOP` statement itself. Shown in the output for orientation.

_Standard table examples_

| # | Method | What it does |
|---|---|---|
| 01 | `std_01_index` | `READ TABLE ... INDEX idx` — direct positional access; no search |
| 02 | `std_02_pr_key_single_comp` | Primary table key, single component (`comp1`); linear search |
| 03 | `std_03_mult_key_full` | Full 3-component primary table key (`comp1`, `comp2`, `comp3`); linear search |
| 04 | `std_04_mult_key_partial_la` | Free key, partial left-aligned primary key (`comp1`, `comp2`); standard tables ignore alignment — linear search |
| 05 | `std_05_mult_key_partial_non` | Free key, partial non-left-aligned (`comp2`, `comp3`); linear search |
| 06 | `std_06_free_key_no_prk_co` | Free key, no primary key component (`comp7` only); linear search |
| 07 | `std_07_free_key_full_prk` | Free key, all primary key components + non-key `comp7`; linear search (free key on standard table is never optimized) |
| 08 | `std_08_freekey_binary_1sort` | `SORT BY comp4` once at the start of the batch, then `BINARY SEARCH` for all reads; sort cost included |
| 09 | `std_09_freekey_binary_nosort` | `BINARY SEARCH` with pre-sorted table; sort cost excluded from timing |
| 10 | `std_10_sec_key_nonuni_so_w1st` | Non-unique sorted secondary key; first read (lazy update) **included** in timing |
| 11 | `std_11_sec_key_nonuni_so_no1st` | Non-unique sorted secondary key; lazy update triggered before timing — **excluded** |
| 12 | `std_12_sec_key_nonuni_sort_idx` | Secondary index on non-unique sorted key; lazy update **included** |
| 13 | `std_13_sec_key_unique_sorted` | Unique sorted secondary key; binary search |
| 14 | `std_14_sec_key_unique_hashed` | Unique hashed secondary key; hash-based access |
| 15 | `std_15_sec_key_unique_sort_idx` | Secondary index on unique sorted key |
| 16 | `std_16_sec_key_nouni_soixno1st` | Secondary index on non-unique sorted key; lazy update **excluded** |
| 17 | `std_17_freekey_binary_withsort` | `SORT BY comp4` before **every** read — anti-pattern; compare with STD_08 |

_Sorted table examples_

| # | Method | What it does |
|---|---|---|
| 01 | `sorted_01_index` | Direct index access |
| 02 | `sorted_02_pr_key_single_comp` | Primary table key, single component; binary search |
| 03 | `sorted_03_mult_key_full` | Full 3-component primary table key; binary search |
| 04 | `sorted_04_mult_key_partial_la` | Free key, left-aligned partial primary key (`comp1`, `comp2`); sorted tables optimize left-aligned access — binary search |
| 05 | `sorted_05_mult_key_partial_non` | Free key, non-left-aligned partial key (`comp2`, `comp3`); alignment gap breaks optimization — linear search |
| 06 | `sorted_06_freekey_noprkeyco` | Free key, no primary key component (`comp7`); linear search |
| 07 | `sorted_07_freekey_full_prk_co` | Free key, all primary key components + non-key `comp7`; runtime uses the primary key components — binary search |
| 08 | `sorted_08_freekey_la_prk_co` | Free key, left-aligned partial primary key components + `comp7`; binary search |
| 09 | `sorted_09_freekey_nonla_prk_co` | Free key, non-left-aligned partial primary key components + `comp7`; linear search |
| 10 | `sorted_10_sec_key_nonuni_so` | Non-unique sorted secondary key; lazy update included |
| 11 | `sorted_11_pr_key_single_co_dyn` | Primary table key, single component — dynamic key specification `('COMP1') = idx`; shows overhead vs. static |

_Hashed table examples_

| # | Method | What it does |
|---|---|---|
| 01 | `hashed_01_pr_key_single_comp` | Primary table key, single component; hash-based access |
| 02 | `hashed_02_mult_key_full` | Full 3-component primary table key; hash-based access |
| 03 | `hashed_03_mult_key_partial_la` | Free key, left-aligned partial primary key (`comp1`, `comp2`); hashed tables require *all* primary key components for hash access — linear search |
| 04 | `hashed_04_mult_key_partial_non` | Free key, non-left-aligned partial key; linear search |
| 05 | `hashed_05_sec_key_nonun_so_idx` | Secondary index on non-unique sorted key; lazy update included |
| 06 | `hashed_06_free_key_no_prk_co` | Free key, no primary key component (`comp7`); linear search |
| 07 | `hashed_07_free_key_full_prk_co` | Free key, all primary key components + non-key `comp7`; runtime uses the primary key components — hash-based access |
| 08 | `hashed_08_free_la_prk_co` | Free key, left-aligned partial primary key components + `comp7`; partial key means no hash — linear search |
| 09 | `hashed_09_sec_k_nu_so_ixno1st` | Secondary index on non-unique sorted key; lazy update excluded |
| 10 | `hashed_10_sec_key_nonuni_so` | Non-unique sorted secondary key; lazy update included |
| 11 | `hashed_11_mult_key_full_dyn` | Full 3-component primary table key — **dynamic** key specification; shows overhead vs. static |

_Table size series_

Four representative access patterns are re-run on three table sizes: 1000 / 10000 / 100000 lines.

| Method | Table category | Access type |
|---|---|---|
| STD_01_INDEX | Standard | Index |
| STD_03_MULT_KEY_FULL | Standard | Linear search |
| SORTED_03_MULT_KEY_FULL | Sorted | Binary search |
| HASHED_02_MULT_KEY_FULL | Hashed | Hash-based access |

In every run, exactly 1,000 distinct positions are accessed, evenly spread across the table. The gap between positions scales with the table size so coverage is always proportional - the same fraction of the table is visited at every size. This isolates the effect of table size from any coverage effect.

The `RELATIVE_TO_SMALLEST` column shows the growth factor relative to the 1000-line table (= 1).


</details>

<br>


<details>
  <summary>🟢 Click to expand for example code</summary>
  <!-- -->

<br>

```abap
"! <p class="shorttext"><strong>Exploring Read Access Performance with Internal Tables</strong><br/>
"! ABAP cheat sheet example class</p>
"!
"! <p>The example class includes several methods that explore the performance of read accesses to
"! internal tables of various kinds.</p>
"! <p>In ADT, choose F9 to run the class.</p>
"!
"! <h2>Note</h2>
"! <ul><li>The example is for exploration, experimentation, and demonstration. It is not intended for accurate
"! runtime or performance testing and is not a suitable method for such purposes. Due to its simplified nature,
"! results may vary and not be entirely accurate, even across multiple runs.</li>
"! <li>Note the disclaimer in the ABAP cheat sheet repository.</li></ul>
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
    CLASS-METHODS class_constructor.

  PROTECTED SECTION.
  PRIVATE SECTION.

    "Types used for describing the examples and storing the results
    TYPES: BEGIN OF ENUM enum_access,
             primary_table_index,
             primary_table_key,
             secondary_table_key,
             free_key,
             secondary_table_index,
             primary_tkey_dynamic,
           END OF ENUM enum_access.

    TYPES: BEGIN OF ENUM enum_category,
             standard,
             sorted,
             hashed,
           END OF ENUM enum_category.

    "Search types behind an access
    "- Describes what kind of search is applied
    "- The search types include:
    "  - binary/index searches that include and exclude the lazy update behavior of a
    "    non-unique sorted secondary key.
    "- search_binary_sort_* types for examples using the BINARY SEARCH addition.
    TYPES: BEGIN OF ENUM enum_search_type,
             search_index,
             search_linear,
             search_binary,
             search_binary_sort_once,
             search_binary_sort_per_read,
             search_binary_incl_lazy_upd,
             search_binary_excl_lazy_upd,
             search_index_incl_lazy_upd,
             search_index_excl_lazy_upd,
             search_hash,
           END OF ENUM enum_search_type.

    TYPES: BEGIN OF s_table_info,
             method_name                   TYPE string,
             median_runtime_per_batch_read TYPE decfloat34,
             table_category                TYPE enum_category,
             access                        TYPE enum_access,
             search_type                   TYPE enum_search_type,
             reads                         TYPE i,
             description                   TYPE string,
           END OF s_table_info,
           tt_table_info TYPE STANDARD TABLE OF s_table_info WITH EMPTY KEY.

    TYPES: BEGIN OF s_size_result,
             method_name                   TYPE string,
             table_category                TYPE enum_category,
             search_type                   TYPE enum_search_type,
             table_lines                   TYPE i,
             reads                         TYPE i,
             median_runtime_per_batch_read TYPE decfloat34,
             relative_to_smallest          TYPE decfloat34,
           END OF s_size_result,
           tt_size_result TYPE STANDARD TABLE OF s_size_result WITH EMPTY KEY.

    "Examples executed with tables of line_count lines
    CLASS-DATA t_table_info TYPE tt_table_info.
    "Examples executed with different table sizes
    CLASS-DATA t_size_series TYPE tt_table_info.
    CLASS-DATA series_table_sizes TYPE STANDARD TABLE OF i WITH EMPTY KEY.

    "Demo internal tables used by the examples

    TYPES: BEGIN OF ty_tab,
             comp1 TYPE i,
             comp2 TYPE i,
             comp3 TYPE i,
             comp4 TYPE i,
             comp5 TYPE i,
             comp6 TYPE i,
             comp7 TYPE i,
           END OF ty_tab.

    CLASS-DATA:
      base_tab                      TYPE STANDARD TABLE OF ty_tab WITH EMPTY KEY,
      base_tab_series               TYPE STANDARD TABLE OF ty_tab WITH EMPTY KEY,

      "Standard tables
      standard_tab                  TYPE TABLE OF ty_tab WITH NON-UNIQUE KEY comp1,
      standard_tab_mult_key_comp    TYPE TABLE OF ty_tab WITH NON-UNIQUE KEY comp1 comp2 comp3,
      standard_tab_non_uni_so_sec_k TYPE TABLE OF ty_tab WITH EMPTY KEY WITH NON-UNIQUE SORTED KEY non_uni_so_key COMPONENTS comp1,
      standard_tab_uni_so_sec_k     TYPE TABLE OF ty_tab WITH EMPTY KEY WITH UNIQUE SORTED KEY uni_so_key COMPONENTS comp1,
      standard_tab_hashed_sec_k     TYPE TABLE OF ty_tab WITH EMPTY KEY WITH UNIQUE HASHED KEY hashed_key COMPONENTS comp1,

      "Sorted tables
      sorted_tab                    TYPE SORTED TABLE OF ty_tab WITH UNIQUE KEY comp1,
      sorted_tab_mult_key_comp      TYPE SORTED TABLE OF ty_tab WITH UNIQUE KEY comp1 comp2 comp3,
      sorted_tab_w_sec_key          TYPE SORTED TABLE OF ty_tab WITH UNIQUE KEY comp1 WITH NON-UNIQUE SORTED KEY sec_key COMPONENTS comp2,

      "Hashed tables
      hashed_tab                    TYPE HASHED TABLE OF ty_tab WITH UNIQUE KEY comp1,
      hashed_tab_mult_key_comp      TYPE HASHED TABLE OF ty_tab WITH UNIQUE KEY comp1 comp2 comp3,
      hashed_tab_w_sec_key          TYPE HASHED TABLE OF ty_tab WITH UNIQUE KEY comp1 WITH NON-UNIQUE SORTED KEY non_uni_so_key COMPONENTS comp2.

    CONSTANTS:
      "Number of table lines for the main examples
      line_count            TYPE i VALUE 10000,
      "Number of reads per measured batch. Linear searches are considerably slower
      "and are therefore measured with fewer reads.
      reads_optimized       TYPE i VALUE 10000,
      reads_linear          TYPE i VALUE 1000,
      reads_sort_per_read   TYPE i VALUE 50,
      "Number of measured batches per example; the median value represents the result
      repetitions           TYPE i VALUE 5,
      "Table size series: largest table and number of distinct lines read in each table
      series_max_line_count TYPE i VALUE 100000,
      series_distinct_keys  TYPE i VALUE 1000.

    "Data objects used for the runtime measurement
    DATA: ts1         TYPE utclong,
          runtime_tab TYPE STANDARD TABLE OF decfloat34 WITH EMPTY KEY,
          keys        TYPE STANDARD TABLE OF i WITH EMPTY KEY,
          idx         TYPE i.

    "Example methods
    METHODS:
      "Standard tables
      std_01_index,
      std_02_pr_key_single_comp,
      std_03_mult_key_full,
      std_04_mult_key_partial_la,
      std_05_mult_key_partial_non,
      std_06_free_key_no_prk_co,
      std_07_free_key_full_prk,
      std_08_freekey_binary_1sort,
      std_09_freekey_binary_nosort,
      std_10_sec_key_nonuni_so_w1st,
      std_11_sec_key_nonuni_so_no1st,
      std_12_sec_key_nonuni_sort_idx,
      std_13_sec_key_unique_sorted,
      std_14_sec_key_unique_hashed,
      std_15_sec_key_unique_sort_idx,
      std_16_sec_key_nouni_soixno1st,
      std_17_freekey_binary_withsort,
      "Sorted tables
      sorted_01_index,
      sorted_02_pr_key_single_comp,
      sorted_03_mult_key_full,
      sorted_04_mult_key_partial_la,
      sorted_05_mult_key_partial_non,
      sorted_06_freekey_noprkeyco,
      sorted_07_freekey_full_prk_co,
      sorted_08_freekey_la_prk_co,
      sorted_09_freekey_nonla_prk_co,
      sorted_10_sec_key_nonuni_so,
      sorted_11_pr_key_single_co_dyn,
      "Hashed tables
      hashed_01_pr_key_single_comp,
      hashed_02_mult_key_full,
      hashed_03_mult_key_partial_la,
      hashed_04_mult_key_partial_non,
      hashed_05_sec_key_nonun_so_idx,
      hashed_06_free_key_no_prk_co,
      hashed_07_free_key_full_prk_co,
      hashed_08_free_la_prk_co,
      hashed_09_sec_k_nu_so_ixno1st,
      hashed_10_sec_key_nonuni_so,
      hashed_11_mult_key_full_dyn,
      "Loop without table access, used to show the loop overhead per read
      baseline_loop_only.

    METHODS:
      "Preparation methods
      free_all_tables,
      prep_std_tabs,
      prep_sorted_tabs,
      prep_hashed_tabs,
      prepare_case IMPORTING table_info TYPE s_table_info,
      prep_series_table IMPORTING method_name     TYPE string
                                  number_of_lines TYPE i,
      build_keys IMPORTING number_of_lines TYPE i
                           reads           TYPE i
                           distinct_keys   TYPE i,
      "Methods for runtime measurement
      store_runtime IMPORTING high TYPE utclong
                              low  TYPE utclong,
      get_median_runtime RETURNING VALUE(median_runtime) TYPE decfloat34,
      "Methods for output
      write_section IMPORTING out  TYPE REF TO if_oo_adt_classrun_out
                              text TYPE string,
      write_access_group IMPORTING out         TYPE REF TO if_oo_adt_classrun_out
                                   title       TYPE string
                                   access_kind TYPE enum_access.

ENDCLASS.



CLASS zcl_demo_abap IMPLEMENTATION.

  METHOD class_constructor.
    "Base table for the main examples
    DO line_count TIMES.
      APPEND VALUE #( comp1 = sy-index comp2 = sy-index comp3 = sy-index comp4 = sy-index
                      comp5 = sy-index comp6 = sy-index comp7 = sy-index ) TO base_tab.
    ENDDO.

    "Base table for the table size series
    DO series_max_line_count TIMES.
      APPEND VALUE #( comp1 = sy-index comp2 = sy-index comp3 = sy-index comp4 = sy-index
                      comp5 = sy-index comp6 = sy-index comp7 = sy-index ) TO base_tab_series.
    ENDDO.

    "The following table describes the examples executed with tables of line_count lines.
    "The method names correspond to the methods in this class. Based on the method name,
    "a dynamic method call is executed. The description provides a short explanation of the example.
    "The other values determine the table category, the type of access, and the search type. The reads value
    "differs for many examples. The expected fast table accesses use more reads than the expected
    "slower accesses.

    t_table_info = VALUE #(
      "Standard tables
      ( method_name = `std_01_index`
        table_category = standard access = primary_table_index search_type = search_index reads = reads_optimized
        description = `Read standard table lines by index` )
      ( method_name = `std_02_pr_key_single_comp`
        table_category = standard access = primary_table_key search_type = search_linear reads = reads_linear
        description = `Read standard table lines by primary table key (single key component)` )
      ( method_name = `std_03_mult_key_full`
        table_category = standard access = primary_table_key search_type = search_linear reads = reads_linear
        description = `Read standard table lines by the full primary table key (multiple key components)` )
      ( method_name = `std_04_mult_key_partial_la`
        table_category = standard access = free_key search_type = search_linear reads = reads_linear
        description = `Read standard table lines by free key: partial, left-aligned primary table key` )
      ( method_name = `std_05_mult_key_partial_non`
        table_category = standard access = free_key search_type = search_linear reads = reads_linear
        description = `Read standard table lines by free key: partial, not left-aligned primary table key` )
      ( method_name = `std_06_free_key_no_prk_co`
        table_category = standard access = free_key search_type = search_linear reads = reads_linear
        description = `Read standard table lines by free key, no primary table key components specified` )
      ( method_name = `std_07_free_key_full_prk`
        table_category = standard access = free_key search_type = search_linear reads = reads_linear
        description = `Read standard table lines by free key: all primary key components plus a non-key component (linear search)` )
      ( method_name = `std_08_freekey_binary_1sort`
        table_category = standard access = free_key search_type = search_binary_sort_once reads = reads_optimized
        description = `Read standard table lines by free key with BINARY SEARCH (one SORT of the unsorted table included in measurement)` )
      ( method_name = `std_09_freekey_binary_nosort`
        table_category = standard access = free_key search_type = search_binary reads = reads_optimized
        description = `Read standard table lines by free key with BINARY SEARCH (SORT not included in measurement)` )
      ( method_name = `std_10_sec_key_nonuni_so_w1st`
        table_category = standard access = secondary_table_key search_type = search_binary_incl_lazy_upd reads = reads_optimized
        description = `Read standard table lines by secondary table key (non-unique sorted key; measurement includes first read after population)` )
      ( method_name = `std_11_sec_key_nonuni_so_no1st`
        table_category = standard access = secondary_table_key search_type = search_binary_excl_lazy_upd reads = reads_optimized
        description = `Read standard table lines by secondary table key (non-unique sorted key; measurement does not include first read after population)` )
      ( method_name = `std_12_sec_key_nonuni_sort_idx`
        table_category = standard access = secondary_table_index search_type = search_index_incl_lazy_upd reads = reads_optimized
        description = `Read standard table lines by secondary table index (non-unique sorted key; measurement includes first read after population)` )
      ( method_name = `std_13_sec_key_unique_sorted`
        table_category = standard access = secondary_table_key search_type = search_binary reads = reads_optimized
        description = `Read standard table lines by secondary table key (unique sorted key)` )
      ( method_name = `std_14_sec_key_unique_hashed`
        table_category = standard access = secondary_table_key search_type = search_hash reads = reads_optimized
        description = `Read standard table lines by secondary table key (unique hashed key)` )
      ( method_name = `std_15_sec_key_unique_sort_idx`
        table_category = standard access = secondary_table_index search_type = search_index reads = reads_optimized
        description = `Read standard table lines by secondary table index (unique sorted key)` )
      ( method_name = `std_16_sec_key_nouni_soixno1st`
        table_category = standard access = secondary_table_index search_type = search_index_excl_lazy_upd reads = reads_optimized
        description = `Read standard table lines by secondary table index (non-unique sorted key; measurement does not include first read after population)` )
      ( method_name = `std_17_freekey_binary_withsort`
        table_category = standard access = free_key search_type = search_binary_sort_per_read reads = reads_sort_per_read
        description = `Read standard table lines by free key with BINARY SEARCH (SORT executed before each read)` )
      "Sorted tables
      ( method_name = `sorted_01_index`
        table_category = sorted access = primary_table_index search_type = search_index reads = reads_optimized
        description = `Read sorted table lines by index` )
      ( method_name = `sorted_02_pr_key_single_comp`
        table_category = sorted access = primary_table_key search_type = search_binary reads = reads_optimized
        description = `Read sorted table lines by primary table key (single key component)` )
      ( method_name = `sorted_03_mult_key_full`
        table_category = sorted access = primary_table_key search_type = search_binary reads = reads_optimized
        description = `Read sorted table lines by the full primary table key (multiple key components)` )
      ( method_name = `sorted_04_mult_key_partial_la`
        table_category = sorted access = free_key search_type = search_binary reads = reads_optimized
        description = `Read sorted table lines by free key: partial, left-aligned primary table key` )
      ( method_name = `sorted_05_mult_key_partial_non`
        table_category = sorted access = free_key search_type = search_linear reads = reads_linear
        description = `Read sorted table lines by free key: partial, not left-aligned primary table key` )
      ( method_name = `sorted_06_freekey_noprkeyco`
        table_category = sorted access = free_key search_type = search_linear reads = reads_linear
        description = `Read sorted table lines by free key, no primary table key components specified` )
      ( method_name = `sorted_07_freekey_full_prk_co`
        table_category = sorted access = free_key search_type = search_binary reads = reads_optimized
        description = `Read sorted table lines by free key: all primary key components plus a non-key component (binary search)` )
      ( method_name = `sorted_08_freekey_la_prk_co`
        table_category = sorted access = free_key search_type = search_binary reads = reads_optimized
        description = `Read sorted table lines by free key, partial, left-aligned primary table key components specified` )
      ( method_name = `sorted_09_freekey_nonla_prk_co`
        table_category = sorted access = free_key search_type = search_linear reads = reads_linear
        description = `Read sorted table lines by free key, partial, not left-aligned primary table key components specified` )
      ( method_name = `sorted_10_sec_key_nonuni_so`
        table_category = sorted access = secondary_table_key search_type = search_binary_incl_lazy_upd reads = reads_optimized
        description = `Read sorted table lines by secondary table key (non-unique sorted key; measurement includes first read after population)` )
      ( method_name = `sorted_11_pr_key_single_co_dyn`
        table_category = sorted access = primary_tkey_dynamic search_type = search_binary reads = reads_optimized
        description = `Read sorted table lines by primary table key (single key component), dynamic key specification` )
      "Hashed tables
      ( method_name = `hashed_01_pr_key_single_comp`
        table_category = hashed access = primary_table_key search_type = search_hash reads = reads_optimized
        description = `Read hashed table lines by primary table key (single key component)` )
      ( method_name = `hashed_02_mult_key_full`
        table_category = hashed access = primary_table_key search_type = search_hash reads = reads_optimized
        description = `Read hashed table lines by the full primary table key (multiple key components)` )
      ( method_name = `hashed_03_mult_key_partial_la`
        table_category = hashed access = free_key search_type = search_linear reads = reads_linear
        description = `Read hashed table lines by free key: partial, left-aligned primary table key` )
      ( method_name = `hashed_04_mult_key_partial_non`
        table_category = hashed access = free_key search_type = search_linear reads = reads_linear
        description = `Read hashed table lines by free key: partial, not left-aligned primary table key` )
      ( method_name = `hashed_05_sec_key_nonun_so_idx`
        table_category = hashed access = secondary_table_index search_type = search_index_incl_lazy_upd reads = reads_optimized
        description = `Read hashed table lines by secondary table index (non-unique sorted key; measurement includes first read after population)` )
      ( method_name = `hashed_06_free_key_no_prk_co`
        table_category = hashed access = free_key search_type = search_linear reads = reads_linear
        description = `Read hashed table lines by free key, no primary table key components specified` )
      ( method_name = `hashed_07_free_key_full_prk_co`
        table_category = hashed access = free_key search_type = search_hash reads = reads_optimized
        description = `Read hashed table lines by free key: all primary key components plus a non-key component (hash-based access)` )
      ( method_name = `hashed_08_free_la_prk_co`
        table_category = hashed access = free_key search_type = search_linear reads = reads_linear
        description = `Read hashed table lines by free key, partial, left-aligned primary table key components specified` )
      ( method_name = `hashed_09_sec_k_nu_so_ixno1st`
        table_category = hashed access = secondary_table_index search_type = search_index_excl_lazy_upd reads = reads_optimized
        description = `Read hashed table lines by secondary table index (non-unique sorted key; measurement does not include first read after population)` )
      ( method_name = `hashed_10_sec_key_nonuni_so`
        table_category = hashed access = secondary_table_key search_type = search_binary_incl_lazy_upd reads = reads_optimized
        description = `Read hashed table lines by secondary table key (non-unique sorted key; measurement includes first read after population)` )
      ( method_name = `hashed_11_mult_key_full_dyn`
        table_category = hashed access = primary_tkey_dynamic search_type = search_hash reads = reads_optimized
        description = `Read hashed table lines by the full primary table key (multiple key components), dynamic key specification` ) ).

    "Table size series
    "The same accesses are executed for different table sizes.
    "Each table is read the same number of times, and the same number of
    "distinct lines are accessed. Only the table size changes.
    t_size_series = VALUE #(
      ( method_name = `STD_01_INDEX`
        table_category = standard access = primary_table_index search_type = search_index reads = reads_optimized )
      ( method_name = `STD_03_MULT_KEY_FULL`
        table_category = standard access = primary_table_key search_type = search_linear reads = reads_linear )
      ( method_name = `SORTED_03_MULT_KEY_FULL`
        table_category = sorted access = primary_table_key search_type = search_binary reads = reads_optimized )
      ( method_name = `HASHED_02_MULT_KEY_FULL`
        table_category = hashed access = primary_table_key search_type = search_hash reads = reads_optimized ) ).

    series_table_sizes = VALUE #( ( 1000 ) ( 10000 ) ( series_max_line_count ) ).
  ENDMETHOD.


  METHOD if_oo_adt_classrun~main.

*&----------------------------------------------------------------------------*
*& Measuring the loop overhead per read without table access (for orientation)
*&----------------------------------------------------------------------------*

    "Note:
    "- loop_overhead_us is intended to reflect the runtime cost of one iteration (i.e. one loop pass) without any table access.
    "- The assumption is that each iteration of LOOP AT keys INTO idx. is fairly constant and costs the same fixed amount
    "  regardless of the total loop length, be it 1000 or 10000 iterations.
    "- The example does not consider potential minor inaccuracies. So, the resulting value represents a rough orientation value.

    build_keys( number_of_lines = line_count reads = reads_optimized distinct_keys = line_count ).
    DO repetitions TIMES.
      ts1 = utclong_current( ).
      baseline_loop_only( ).
      store_runtime( high = utclong_current( ) low = ts1 ).
    ENDDO.
    DATA(loop_overhead_us) = round( val = get_median_runtime( ) / reads_optimized * 1000000 dec = 4 ).

*&---------------------------------------------------------------------*
*& Main examples with tables of line_count lines
*&---------------------------------------------------------------------*

    "Note:
    "- The t_table_info table contains the method names of the examples to be executed.
    "  The methods are called dynamically based on the method name.
    "- Before the runtime measurement, the build_keys method determines the lookup keys used
    "  in each measured batch of reads. See the keys table that is iterated in the respective
    "  methods for runtime measurement. The purpose is to avoid measuring with key values going
    "  one after another (1, 2, 3, ...) such as sy-index values.
    "- The DO loop represents batch runs in which table reads are executed. The example is set up to
    "  perform 5 repetitions.
    "- Some examples are intended to show specific behavior based on a prerequisite (see the
    "  prepare_case method). For example, a SORT is implemented, which should not be part of the
    "  runtime measurement.
    "- The runtime measurement in the example is performed by retrieving a timestamp using
    "  utclong_current( ) before and after the dynamic method call. The difference is stored in the
    "  runtime_tab table.
    "- The get_median_runtime method returns the median of the collected batch runtimes. The resulting
    "  value is in microseconds.

    LOOP AT t_table_info REFERENCE INTO DATA(info).
      info->method_name = to_upper( info->method_name ).

      "Lookup keys scattered over the entire table, calculated before the measurement
      build_keys( number_of_lines = line_count reads = info->reads distinct_keys = line_count ).

      DO repetitions TIMES.
        "Populating the tables anew and executing case-specific preparation steps.
        "Neither is part of the measurement.
        prepare_case( info->* ).

        "One measurement for the complete batch of reads
        ts1 = utclong_current( ).
        CALL METHOD (info->method_name).
        store_runtime( high = utclong_current( ) low = ts1 ).
      ENDDO.

      "The get_median_runtime method returns the median of the collected batch runtimes.
      "This value is in seconds. One batch covers info->reads reads in a single loop.
      "Dividing the total batch time by the number of reads normalizes the result to a per-read value.
      "This enables direct comparison: fast accesses use 10000 reads per batch, slower (linear) accesses use 1000.
      "The division by reads makes all values directly comparable regardless of the batch size.
      "The multiplication by 1000000 converts the result from seconds to microseconds to make it more readable.
      info->median_runtime_per_batch_read = round( val = get_median_runtime( ) / info->reads * 1000000 dec = 4 ).
    ENDLOOP.

*&---------------------------------------------------------------------*
*& Table size series
*&---------------------------------------------------------------------*

    "Note:
    "The purpose of the table size series is to show how the runtime scales with table size
    "for the same access pattern (index, standard key, sorted key, hashed key).

    DATA size_results TYPE tt_size_result.
    "Baseline for relative comparison within each access pattern.
    "The smallest table is set to 1.0; larger tables are expressed as a multiple of it.
    DATA smallest_runtime TYPE decfloat34.

    "Outer loop: one iteration per access pattern (index, standard key, sorted key, hashed key)
    LOOP AT t_size_series INTO DATA(series_case).
      CLEAR smallest_runtime.

      "Inner loop: one iteration per table size (1000, 10000, 100000 lines)
      LOOP AT series_table_sizes INTO DATA(number_of_lines).
        "Populate the series table with the current number of lines for this access pattern
        prep_series_table( method_name = series_case-method_name number_of_lines = number_of_lines ).

        build_keys( number_of_lines = number_of_lines
                    reads           = series_case-reads
                    distinct_keys   = series_distinct_keys ).

        "The following method call represents a warm-up run that is not measured. The method is executed
        "once before timing starts to account for potential runtime measurement hiccups.
        CALL METHOD (series_case-method_name).

        "Collecting timing samples for this table size, similar to the main measurement above
        DO repetitions TIMES.
          ts1 = utclong_current( ).
          CALL METHOD (series_case-method_name).
          store_runtime( high = utclong_current( ) low = ts1 ).
        ENDDO.

        "Retrieving the median runtime per single read in microseconds across all measured batches
        DATA(runtime_per_read) = get_median_runtime( ) / series_case-reads * 1000000.
        "The first (i.e. the smallest) table size anchors the relative scale at 1.0.
        "Expected outcome:
        "- For index and hashed key accesses, this ratio should be fairly constant and stay near 1.0,
        "  despite a growing table size.
        "- For sorted key access (binary search) it should grow logarithmically with table size.
        "- For standard key access (linear search) it should grow proportionally with table size.
        IF smallest_runtime IS INITIAL.
          smallest_runtime = runtime_per_read.
        ENDIF.

        APPEND VALUE #( method_name          = series_case-method_name
                        table_category       = series_case-table_category
                        search_type          = series_case-search_type
                        table_lines          = number_of_lines
                        reads                = series_case-reads
                        median_runtime_per_batch_read  = round( val = runtime_per_read dec = 4 )
                        relative_to_smallest = COND #( WHEN smallest_runtime > 0
                                                       THEN round( val = runtime_per_read / smallest_runtime dec = 2 ) ) )
               TO size_results.
      ENDLOOP.
    ENDLOOP.

    free_all_tables( ).

*&---------------------------------------------------------------------*
*& Output
*&---------------------------------------------------------------------*

    SORT t_table_info BY median_runtime_per_batch_read ASCENDING.

    write_section( out = out text = `Overall result (runtime per batch read in microseconds)` ).
    out->write( `Note:` ).
    out->write( |- Each value is the median of { repetitions } measured batches, divided by the number of reads.| ).
    out->write( |- The runtime measurement includes the loop overhead per read without table access: { loop_overhead_us } microseconds.| ).
    out->write( `- Linear searches are measured with fewer reads (see the READS column). The values per read should remain comparable.` ).
    out->write( |\n| ).
    out->write( |\n| ).
    out->write( t_table_info ).

    write_access_group( out = out title = `Result for primary table index accesses` access_kind = primary_table_index ).
    write_access_group( out = out title = `Result for secondary table index accesses` access_kind = secondary_table_index ).
    write_access_group( out = out title = `Result for primary table key accesses` access_kind = primary_table_key ).
    write_access_group( out = out title = `Result for secondary table key accesses` access_kind = secondary_table_key ).
    write_access_group( out = out title = `Result for free key accesses` access_kind = free_key ).

    write_section( out = out text = `Result for primary table key accesses (dynamic key specification), compared to static equivalents` ).
    out->write( |\n| ).
    out->write( VALUE tt_table_info( FOR dyn IN t_table_info
                                     WHERE ( method_name = `SORTED_02_PR_KEY_SINGLE_COMP`
                                          OR method_name = `SORTED_11_PR_KEY_SINGLE_CO_DYN`
                                          OR method_name = `HASHED_02_MULT_KEY_FULL`
                                          OR method_name = `HASHED_11_MULT_KEY_FULL_DYN` )
                                     ( dyn ) ) ).

    write_section( out = out text = `Table size series` ).
    out->write( `Note:` ).
    out->write( |- Each table size is read { reads_optimized } times (linear search: { reads_linear } times).| ).
    out->write( |- In each table, the same number of distinct lines ({ series_distinct_keys }) is accessed, | &&
                `evenly spread over the table. Only the table size changes.` ).
    out->write( `- Expected result:` ).
    out->write( `  - Index access and hashed key access remain fairly constant` ).
    out->write( `  - Sorted key access grows logarithmically` ).
    out->write( `  - Standard table key access grows linearly` ).
    out->write( `- The RELATIVE_TO_SMALLEST value compares each value with the smallest table size of the same example.` ).
    out->write( |\n| ).
    out->write( |\n| ).
    out->write( size_results ).

  ENDMETHOD.


  METHOD build_keys.
    "Note:
    "- The goal of the build_keys method is to populate the keys table with exactly reads entries,
    "  i.e. one lookup position per read in the benchmark loop. Note that the keys table is iterated in the respective example
    "  methods for runtime measurement.
    "- The implementation ensures that these positions are scattered across the table to avoid sequential keys such as 1, 2, 3, ...,
    "  which could produce artificially fast runtimes.
    "- Purpose of the method's parameters:
    "  - number_of_lines: Total lines in the table being measured
    "  - distinct_keys: How many different table positions to cover
    "  - reads: How many keys to produce; may differ from distinct_keys

    CLEAR keys.

    "Filling the pool with distinct_keys positions spread evenly across the full table
    "- For the main examples, the following logic mostly applies: distinct_keys = number_of_lines = 10000.
    "  The gap is 1 and the pool table is filled with the values 1, 2, 3, ..., 10000.
    "- For the table size series, the situation is different: distinct_keys = series_distinct_keys = 1000,
    "  but the table can have up to 100000 lines.
    "- The implementation ensures that the 1000 positions are spread evenly across the entire table,
    "  regardless of its size. The gap therefore scales with the table size, and the 1000 positions still
    "  cover the entire table, providing a more meaningful and balanced distribution.
    "- Example:
    "    1000-line table: gap =   1 -> pool = 1,   2,   3, ...,  1000
    "   10000-line table: gap =  10 -> pool = 1,  11,  21, ...,  9991
    "  100000-line table: gap = 100 -> pool = 1, 101, 201, ..., 99901

    DATA(gap) = number_of_lines DIV distinct_keys.
    DATA pool TYPE STANDARD TABLE OF i WITH EMPTY KEY.
    DO distinct_keys TIMES.
      APPEND ( sy-index - 1 ) * gap + 1 TO pool.
    ENDDO.

    "Shuffling the pool of distinct keys to avoid sequential access patterns
    "- The pool table is an intermediate working set, and is sorted at this stage (e.g. 1, 2, 3,
    "  or 1, 101, 201, ...).
    "- The shuffling is done by swapping random pairs of entries in the pool table. A class is used to
    "  create random integer values. Using seed 42 keeps the shuffle deterministic.
    "- Doubling distinct_keys should provide a sufficient number of swap pairs to break up the original order.
    "- Example result:
    "  - Pool before shuffle: distinct_keys positions spread across the table, e.g. 1, 101, 201, ..., 99901
    "  - Pool after shuffle: the same positions, randomised to avoid sequential access, e.g. 45701, 201, 88301, ...

    DATA(rng) = cl_abap_random_int=>create( seed = 42 min = 1 max = distinct_keys ).
    DATA(swaps) = distinct_keys * 2.
    DO swaps TIMES.
      DATA(i) = rng->get_next( ).
      DATA(j) = rng->get_next( ).
      DATA(tmp) = pool[ i ].
      pool[ i ] = pool[ j ].
      pool[ j ] = tmp.
    ENDDO.

    "Building the final keys table on which the loops are based when executing the runtime measurement.
    "- The reads value determines how many keys to produce. This value may differ from the distinct_keys value.
    "- The benchmark needs exactly reads lookup keys, but pool always has exactly distinct_keys entries.
    "  That is why keys cannot simply use pool entries directly.
    "- The following implementation handles three distinct call patterns:
    "  - 1) Main examples: reads = distinct_keys, e.g. reads = 10000, distinct_keys = 10000.
    "       Same size: keys represents one full pass through pool.
    "  - 2) Examples with expected slower access and fewer reads: reads < distinct_keys, e.g. reads = 1000, distinct_keys = 10000.
    "       keys needs fewer entries than pool. The MOD never wraps (see the wrapping with the table size series case), so keys
    "       contains just the first 1000 entries of pool.
    "  - 3) Table size series: reads > distinct_keys, e.g. reads = reads_optimized = 10000, distinct_keys = 1000.
    "       keys needs more entries than pool. Therefore, the pool is cycled (MOD wraps) to cover enough reads for stable timing.
    "- This single loop implementation handles all three cases.
    "- Describing the implementation with an example using few entries in pool:
    "  - The assumption is that pool has 5 entries
    "    pool = [ 47, 12, 83, 5, 61 ]
    "  - Building keys with exactly reads entries: one entry per read the benchmark will perform.
    "  - reads can be larger, equal, or smaller than distinct_keys due to the example setup. One formula in the APPEND statement
    "    handles all three.
    "  - Case 1: reads = distinct_keys = 5
    "    - pool has 5 entries, 5 keys are needed: keys represents one full pass through pool.
    "       sy-index  formula              pool index  value appended to keys
    "       1         (1-1) MOD 5 + 1 = 1   pool[1]       47
    "       2         (2-1) MOD 5 + 1 = 2   pool[2]       12
    "       3         (3-1) MOD 5 + 1 = 3   pool[3]       83
    "       4         (4-1) MOD 5 + 1 = 4   pool[4]        5
    "       5         (5-1) MOD 5 + 1 = 5   pool[5]       61
    "  - Case 2: reads = 3, distinct_keys = 5
    "    - pool has 5 entries, but only 3 keys are needed (3 iterations; purpose: fewer reads to keep
    "      timing manageable for linear search examples).
    "       sy-index  formula              pool index  value appended to keys
    "       1         (1-1) MOD 5 + 1 = 1   pool[1]       47
    "       2         (2-1) MOD 5 + 1 = 2   pool[2]       12
    "       3         (3-1) MOD 5 + 1 = 3   pool[3]       83
    "  - Case 3: reads = 10, distinct_keys = 3
    "    - pool only has 3 entries, but 10 keys are needed for stable timing; pool must be cycled and, consequently, MOD wraps.
    "    - In the example, a pool with 1000 entries is cycled 10 times to produce 10000 keys.
    "       sy-index  formula               pool index  value appended to keys
    "       1         ( 1-1) MOD 3 + 1 = 1   pool[1]       47
    "       2         ( 2-1) MOD 3 + 1 = 2   pool[2]       12
    "       3         ( 3-1) MOD 3 + 1 = 3   pool[3]       83
    "       4         ( 4-1) MOD 3 + 1 = 1   pool[1]       47  (wraps back)
    "       5         ( 5-1) MOD 3 + 1 = 2   pool[2]       12
    "       6         ( 6-1) MOD 3 + 1 = 3   pool[3]       83
    "       7         ( 7-1) MOD 3 + 1 = 1   pool[1]       47  (wraps again)
    "       8         ( 8-1) MOD 3 + 1 = 2   pool[2]       12
    "       9         ( 9-1) MOD 3 + 1 = 3   pool[3]       83
    "       10        (10-1) MOD 3 + 1 = 1   pool[1]       47  (wraps again)

    DO reads TIMES.
      APPEND pool[ ( sy-index - 1 ) MOD distinct_keys + 1 ] TO keys.
    ENDDO.
  ENDMETHOD.


  METHOD prepare_case.
    "Populating the relevant tables anew so that each measurement starts afresh
    CASE table_info-table_category.
      WHEN standard.
        prep_std_tabs( ).
      WHEN sorted.
        prep_sorted_tabs( ).
      WHEN hashed.
        prep_hashed_tabs( ).
    ENDCASE.

    "Preparation steps for selected examples
    CASE table_info-method_name.
      WHEN `STD_08_FREEKEY_BINARY_1SORT` OR `STD_17_FREEKEY_BINARY_WITHSORT`.
        "The example implementation uses 50 random swaps to displace comp4 values throughout
        "the table.
        "The idea is to create a more realistic sorting scenario for comp4-based SORT operations.
        DATA(rng) = cl_abap_random_int=>create( seed = 42 min = 1 max = line_count ).
        DO 50 TIMES.
          DATA(p) = rng->get_next( ).
          DATA(q) = rng->get_next( ).
          DATA(swap) = standard_tab[ p ]-comp4.
          standard_tab[ p ]-comp4 = standard_tab[ q ]-comp4.
          standard_tab[ q ]-comp4 = swap.
        ENDDO.
      WHEN `STD_09_FREEKEY_BINARY_NOSORT`.
        "The SORT required for BINARY SEARCH is not included in the measurement
        SORT standard_tab BY comp4 ASCENDING.
      WHEN `STD_11_SEC_KEY_NONUNI_SO_NO1ST` OR `STD_16_SEC_KEY_NOUNI_SOIXNO1ST`.
        "Non-unique sorted secondary table keys are updated lazily, i.e. upon the first
        "access using the key. This first access is not included in the measurement.
        READ TABLE standard_tab_non_uni_so_sec_k TRANSPORTING NO FIELDS WITH TABLE KEY non_uni_so_key COMPONENTS comp1 = 1.
      WHEN `HASHED_09_SEC_K_NU_SO_IXNO1ST`.
        "See above
        READ TABLE hashed_tab_w_sec_key TRANSPORTING NO FIELDS WITH TABLE KEY non_uni_so_key COMPONENTS comp2 = 1.
    ENDCASE.
  ENDMETHOD.


  METHOD free_all_tables.
    "Clearing all tables to ensure that each measurement starts with a fresh table population.
    FREE: standard_tab, standard_tab_mult_key_comp, standard_tab_non_uni_so_sec_k,
          standard_tab_uni_so_sec_k, standard_tab_hashed_sec_k,
          sorted_tab, sorted_tab_mult_key_comp, sorted_tab_w_sec_key,
          hashed_tab, hashed_tab_mult_key_comp, hashed_tab_w_sec_key.
  ENDMETHOD.


  METHOD prep_std_tabs.
    "Populating the relevant tables anew so that each measurement starts afresh.
    free_all_tables( ).
    INSERT LINES OF base_tab INTO TABLE: standard_tab, standard_tab_mult_key_comp, standard_tab_non_uni_so_sec_k,
                                         standard_tab_uni_so_sec_k, standard_tab_hashed_sec_k.
  ENDMETHOD.


  METHOD prep_sorted_tabs.
    "Populating the relevant tables anew so that each measurement starts afresh.
    free_all_tables( ).
    INSERT LINES OF base_tab INTO TABLE: sorted_tab, sorted_tab_mult_key_comp, sorted_tab_w_sec_key.
  ENDMETHOD.


  METHOD prep_hashed_tabs.
    "Populating the relevant tables anew so that each measurement starts afresh.
    free_all_tables( ).
    INSERT LINES OF base_tab INTO TABLE: hashed_tab, hashed_tab_mult_key_comp, hashed_tab_w_sec_key.
  ENDMETHOD.


  METHOD prep_series_table.
    "For the table size series, populating only those tables used by the example.
    free_all_tables( ).
    CASE method_name.
      WHEN `STD_01_INDEX`.
        INSERT LINES OF base_tab_series TO number_of_lines INTO TABLE standard_tab.
      WHEN `STD_03_MULT_KEY_FULL`.
        INSERT LINES OF base_tab_series TO number_of_lines INTO TABLE standard_tab_mult_key_comp.
      WHEN `SORTED_03_MULT_KEY_FULL`.
        INSERT LINES OF base_tab_series TO number_of_lines INTO TABLE sorted_tab_mult_key_comp.
      WHEN `HASHED_02_MULT_KEY_FULL`.
        INSERT LINES OF base_tab_series TO number_of_lines INTO TABLE hashed_tab_mult_key_comp.
    ENDCASE.
  ENDMETHOD.


  METHOD store_runtime.
    cl_abap_utclong=>diff( EXPORTING high    = high
                                     low     = low
                           IMPORTING seconds = DATA(seconds) ).

    APPEND seconds TO runtime_tab.
  ENDMETHOD.


  METHOD get_median_runtime.
    "Note:
    "- The method returns the median value of the collected runtime deltas and clears the table
    "  for the next measurement round.
    "- The median is used instead of the average because a single, unexpectedly slow
    "  iteration regardless of its cause would have a disproportionate effect on the average,
    "  while the median (i.e. the value at the midpoint of the sorted list) is
    "  unaffected by potential, external runtime-impacting effects.
    "- For an odd number of entries the middle element is used directly. For an even number,
    "  the calculation ( n + 1 ) DIV 2 rounds down to the lower of the two middle elements.

    SORT runtime_tab BY table_line ASCENDING.
    median_runtime = runtime_tab[ ( lines( runtime_tab ) + 1 ) DIV 2 ].
    CLEAR runtime_tab.
  ENDMETHOD.


  METHOD write_section.
    out->write( |\n| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |*& { text }| ).
    out->write( |*&{ repeat( val = `-` occ = strlen( text ) + 2 ) }*| ).
    out->write( |\n| ).
  ENDMETHOD.


  METHOD write_access_group.
    write_section( out = out text = title ).
    out->write( |\n| ).
    out->write( VALUE tt_table_info( FOR line IN t_table_info
                                     WHERE ( access = access_kind )
                                     ( line ) ) ).
  ENDMETHOD.


  METHOD baseline_loop_only.
    LOOP AT keys INTO idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_01_index.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab TRANSPORTING NO FIELDS INDEX idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_02_pr_key_single_comp.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab TRANSPORTING NO FIELDS WITH TABLE KEY comp1 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_03_mult_key_full.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_mult_key_comp TRANSPORTING NO FIELDS WITH TABLE KEY comp1 = idx comp2 = idx comp3 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_04_mult_key_partial_la.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp1 = idx comp2 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_05_mult_key_partial_non.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp2 = idx comp3 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_06_free_key_no_prk_co.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp7 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_07_free_key_full_prk.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp1 = idx comp2 = idx comp3 = idx comp7 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_08_freekey_binary_1sort.
    SORT standard_tab BY comp4 ASCENDING.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab TRANSPORTING NO FIELDS WITH KEY comp4 = idx BINARY SEARCH.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_09_freekey_binary_nosort.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab TRANSPORTING NO FIELDS WITH KEY comp4 = idx BINARY SEARCH.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_10_sec_key_nonuni_so_w1st.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_non_uni_so_sec_k TRANSPORTING NO FIELDS WITH TABLE KEY non_uni_so_key COMPONENTS comp1 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_11_sec_key_nonuni_so_no1st.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_non_uni_so_sec_k TRANSPORTING NO FIELDS WITH TABLE KEY non_uni_so_key COMPONENTS comp1 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_12_sec_key_nonuni_sort_idx.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_non_uni_so_sec_k TRANSPORTING NO FIELDS USING KEY non_uni_so_key INDEX idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_13_sec_key_unique_sorted.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_uni_so_sec_k TRANSPORTING NO FIELDS WITH TABLE KEY uni_so_key COMPONENTS comp1 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_14_sec_key_unique_hashed.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_hashed_sec_k TRANSPORTING NO FIELDS WITH TABLE KEY hashed_key COMPONENTS comp1 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_15_sec_key_unique_sort_idx.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_uni_so_sec_k TRANSPORTING NO FIELDS USING KEY uni_so_key INDEX idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_16_sec_key_nouni_soixno1st.
    LOOP AT keys INTO idx.
      READ TABLE standard_tab_non_uni_so_sec_k TRANSPORTING NO FIELDS USING KEY non_uni_so_key INDEX idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD std_17_freekey_binary_withsort.
    "Note:
    "- This method represents an anti-pattern: sorting the table before each read.
    "- The prepare_case method applies several random comp4 value swaps before each
    "  batch run to create a more realistic sorting effect (at least for the first run;
    "  subsequent sorts are applied on an already sorted table). Nevertheless, the runtime
    "  compared to other examples using BINARY SEARCH should be visible.
    LOOP AT keys INTO idx.
      SORT standard_tab BY comp4 ASCENDING.
      READ TABLE standard_tab TRANSPORTING NO FIELDS WITH KEY comp4 = idx BINARY SEARCH.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_01_index.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab TRANSPORTING NO FIELDS INDEX idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_02_pr_key_single_comp.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab TRANSPORTING NO FIELDS WITH TABLE KEY comp1 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_03_mult_key_full.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab_mult_key_comp TRANSPORTING NO FIELDS WITH TABLE KEY comp1 = idx comp2 = idx comp3 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_04_mult_key_partial_la.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp1 = idx comp2 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_05_mult_key_partial_non.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp2 = idx comp3 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_06_freekey_noprkeyco.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp7 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_07_freekey_full_prk_co.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp1 = idx comp2 = idx comp3 = idx comp7 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_08_freekey_la_prk_co.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp1 = idx comp2 = idx comp7 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_09_freekey_nonla_prk_co.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp2 = idx comp3 = idx comp7 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_10_sec_key_nonuni_so.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab_w_sec_key TRANSPORTING NO FIELDS WITH TABLE KEY sec_key COMPONENTS comp2 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD sorted_11_pr_key_single_co_dyn.
    LOOP AT keys INTO idx.
      READ TABLE sorted_tab TRANSPORTING NO FIELDS WITH TABLE KEY ('COMP1') = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_01_pr_key_single_comp.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab TRANSPORTING NO FIELDS WITH TABLE KEY comp1 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_02_mult_key_full.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab_mult_key_comp TRANSPORTING NO FIELDS WITH TABLE KEY comp1 = idx comp2 = idx comp3 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_03_mult_key_partial_la.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp1 = idx comp2 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_04_mult_key_partial_non.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp2 = idx comp3 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_05_sec_key_nonun_so_idx.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab_w_sec_key TRANSPORTING NO FIELDS USING KEY non_uni_so_key INDEX idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_06_free_key_no_prk_co.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp7 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_07_free_key_full_prk_co.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp1 = idx comp2 = idx comp3 = idx comp7 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_08_free_la_prk_co.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab_mult_key_comp TRANSPORTING NO FIELDS WITH KEY comp1 = idx comp2 = idx comp7 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_09_sec_k_nu_so_ixno1st.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab_w_sec_key TRANSPORTING NO FIELDS USING KEY non_uni_so_key INDEX idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_10_sec_key_nonuni_so.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab_w_sec_key TRANSPORTING NO FIELDS WITH TABLE KEY non_uni_so_key COMPONENTS comp2 = idx.
    ENDLOOP.
  ENDMETHOD.


  METHOD hashed_11_mult_key_full_dyn.
    LOOP AT keys INTO idx.
      READ TABLE hashed_tab_mult_key_comp TRANSPORTING NO FIELDS WITH TABLE KEY ('COMP1') = idx ('COMP2') = idx ('COMP3') = idx.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.
```

</details>


<p align="right"><a href="#top">⬆️ back to top</a></p>

### Generic Table Types with Formal Parameters of Methods and Field Symbols


- [Formal parameters](https://help.sap.com/docs/abap-cloud/abap-keyword/formal-parameter) of methods or [field symbols](https://help.sap.com/docs/abap-cloud/abap-keyword/field-symbol) can be specified with generic types.
- At runtime, the actual data type is copied from the assigned [actual parameter](https://help.sap.com/docs/abap-cloud/abap-keyword/actual-parameter) or memory area, i.e. they receive the complete data type only when an actual parameter is passed or a memory area is assigned.
- Among them, there are generic table types. For more information, refer to the [Data Types and Objects](16_Data_Types_and_Objects.md) cheat sheet and the [documentation](https://help.sap.com/docs/abap-cloud/abap-keyword/generic-abap-types).
- The following example mainly demonstrates formal parameters of methods that are typed with generic table types. The method calls and the tables passed are only possible if the generic types fit. For example, you cannot pass a hashed table to a method whose importing parameter is typed with the generic type `INDEX TABLE`. Invalid method calls and table passing are commented out.

```abap
CLASS zcl_demo_abap DEFINITION
      PUBLIC
      FINAL
      CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
    CLASS-METHODS process_any_table IMPORTING itab TYPE ANY TABLE.
    CLASS-METHODS process_standard_tables1 IMPORTING itab TYPE STANDARD TABLE.
    CLASS-METHODS process_standard_tables2 IMPORTING itab TYPE TABLE.
    CLASS-METHODS process_sorted_tables IMPORTING itab TYPE SORTED TABLE.
    CLASS-METHODS process_hashed_tables IMPORTING itab TYPE HASHED TABLE.
    CLASS-METHODS process_index_tables IMPORTING itab TYPE INDEX TABLE.

ENDCLASS.

CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.

    DATA standard_tab TYPE TABLE OF string WITH EMPTY KEY.
    DATA sorted_tab TYPE SORTED TABLE OF string WITH NON-UNIQUE KEY table_line.
    DATA hashed_tab TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.

    "ANY TABLE
    process_any_table( standard_tab ).
    process_any_table( sorted_tab ).
    process_any_table( hashed_tab ).

    "(STANDARD) TABLE
    process_standard_tables1( standard_tab ).
    "process_standard_tables1( sorted_tab ).
    "process_standard_tables1( hashed_tab ).
    process_standard_tables2( standard_tab ).
    "process_standard_tables2( sorted_tab ).
    "process_standard_tables2( hashed_tab ).

    "SORTED TABLE
    "process_sorted_tables( standard_tab ).
    process_sorted_tables( sorted_tab ).
    "process_sorted_tables( hashed_tab ).

    "HASHED TABLE
    "process_hashed_tables( standard_tab ).
    "process_hashed_tables( sorted_tab ).
    process_hashed_tables( hashed_tab ).

    "INDEX TABLE
    process_index_tables( standard_tab ).
    process_index_tables( sorted_tab ).
    "process_index_tables( hashed_tab ).


    "Note: Field symbols can also be typed with generic types.
    FIELD-SYMBOLS <fs_std_table> TYPE table.
    ASSIGN standard_tab TO <fs_std_table>.
    "ASSIGN sorted_tab TO <fs_std_table>.
    "ASSIGN hashed_tab TO <fs_std_table>.

    FIELD-SYMBOLS <fs_index_table> TYPE INDEX TABLE.
    ASSIGN standard_tab TO <fs_index_table>.
    ASSIGN sorted_tab TO <fs_index_table>.
    "ASSIGN hashed_tab TO <fs_index_table>.

  ENDMETHOD.
  METHOD process_any_table.
  ENDMETHOD.

  METHOD process_hashed_tables.
  ENDMETHOD.

  METHOD process_index_tables.
  ENDMETHOD.

  METHOD process_sorted_tables.
  ENDMETHOD.

  METHOD process_standard_tables1.
  ENDMETHOD.

  METHOD process_standard_tables2.
  ENDMETHOD.

ENDCLASS.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Searching and Replacing Substrings in Internal Tables with Character-Like Data Types

You can use [`FIND ... IN TABLE`](https://help.sap.com/docs/abap-cloud/abap-keyword/find-in-table-itab) statements to search for substrings in internal tables (standard tables without secondary table keys; with character-like line type) line by line. 

``` abap
DATA(str_table) = VALUE string_table( ( `aZbzZ` ) ( `cdZze` ) ( `Zzzf` ) ( `ghz` ) ).

"Finding all occurrences in a table
"Note: res_tab is of type match_result_tab 
"You can also restrict the search range in an internal table; see an example in REPLACE ... IN TABLE
FIND ALL OCCURRENCES OF `Z`
  IN TABLE str_table
  RESULTS DATA(res_tab)
  RESPECTING CASE.

"4 entries in table res_tab (tables in SUBMATCHES are initial since no regular expression is used)
"1. line: 1, offset: 1, length: 1, submatches: (initial)
"2. line: 1, offset: 4, length: 1, ...
"3. line: 2, offset: 2, length: 1, ...
"4. line: 3, offset: 0, length: 1, ...

"Finding the first occurrence in a table
"Note: res_struc, which is declared inline here, is of type match_result 
FIND FIRST OCCURRENCE OF `Z`
  IN TABLE str_table
  RESULTS DATA(res_struc)
  RESPECTING CASE.

"Entries in structure res_struc 
"line: 1, offset: 1, length: 1, submatches: (initial)

"Alternative to the statement above (storing the information in individual data objects)
FIND FIRST OCCURRENCE OF `Z`
  IN TABLE str_table
  MATCH LINE DATA(line)    "1
  MATCH OFFSET DATA(off)   "1 
  MATCH LENGTH DATA(len)   "1
  RESPECTING CASE.
```

Replacements in internal tables with [`REPLACE ... IN TABLE`](https://help.sap.com/docs/abap-cloud/abap-keyword/replace-in-table-itab):

``` abap
DATA(str_table_original) = VALUE string_table( ( `aZbzZ` ) ( `cdZze` ) ( `Zzzf` ) ( `ghz` ) ).
DATA(str_table) = str_table_original.

"Replacing all occurrences in a table
"RESULTS addition: Storing information in an internal table of type repl_result_tab
REPLACE ALL OCCURRENCES OF `Z`
  IN TABLE str_table
  WITH `#`
  RESULTS DATA(res_table)
  RESPECTING CASE.

"str_table: a#bz# / cd#ze / #zzf / ghz
"res_table:
"LINE  OFFSET  LENGTH
"1     1       1
"1     4       1
"2     2       1
"3     0       1

str_table = str_table_original.

"Replacing the first occurrence in a table
"RESULTS addition: Storing information in a structure of type repl_result
REPLACE FIRST OCCURRENCE OF `Z`
  IN TABLE str_table
  WITH `#`
  RESULTS DATA(res_structure)
  RESPECTING CASE.

"str_table: a#bzZ / cdZze / Zzzf / ghz
"res_structure:
"LINE  OFFSET  LENGTH
"1     1       1

str_table = str_table_original.

"Restricting the search range in an internal table
REPLACE ALL OCCURRENCES OF `Z`
  IN TABLE str_table
  FROM 1 TO 2
  WITH `#`
  RESPECTING CASE.

"str_table: a#bz# / cd#ze / Zzzf / ghz

str_table = str_table_original.

"Offsets can be optionally specified (also only the offset of start or end line possible)
REPLACE ALL OCCURRENCES OF `Z`
  IN TABLE str_table
  FROM 1 OFFSET 3 TO 2 OFFSET 2
  WITH `#`
  RESPECTING CASE.

"str_table: aZbz# / cdZze / Zzzf / ghz
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Ranges Tables

- Internal tables that have the predefined columns `SIGN`, `OPTION`, `LOW`, and `HIGH` 
  - `SIGN`: type c with length 1; indicates whether each line is included (`I`) or excluded (`E`) from the result set.
  - `OPTION`: type c with length 2; specifies the selection option for the condition. It uses comparison operators such as `EQ`, `NE`, `GE`, `GT`, `LE`, `LT`, `CP`, `NP`, `BT`, `NB`. Special rules apply for certain operators such as when using `CP` or `NP`, the `LOW` and `HIGH` columns must be character values.
  - `LOW`: The lower comparison value.
  - `HIGH`: The higher comparison value.
- Declared with the `TYPE RANGE OF` addition in `DATA` and `TYPES` statements 
- Used to store range conditions that can be evaluated in expressions using the `IN` operator (each row in the table represents a separate comparison)

```abap
"Populating an integer table with values from 1 to 20
TYPES int_tab_type TYPE TABLE OF i WITH EMPTY KEY.
DATA(inttab) = VALUE int_tab_type( FOR x = 1 WHILE x <= 20 ( x ) ).

"Declaring a ranges table
DATA rangestab TYPE RANGE OF i.

"Populating a ranges table using VALUE
rangestab = VALUE #( sign   = 'I'
                     option = 'BT' ( low = 1  high = 3 )
                                   ( low = 6  high = 8 )
                                   ( low = 12 high = 15 )
                     option = 'GE' ( low = 18 ) ).

"Using a SELECT statement and the IN addition to retrieve internal table
"content based on the ranges table specifications
SELECT * FROM @inttab AS tab
    WHERE table_line IN @rangestab
    INTO TABLE @DATA(result).
"result: 1, 2, 3, 6, 7, 8, 12, 13, 14, 15, 18, 19, 20
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Comparing Content of Compatible Internal Tables 

You can compare internal tables: 
- Using the methods of the `CL_ABAP_DIFF` class to compare the content of two compatible index tables programmatically. 
  - Find more information in the class documentation and in the [ABAP Keyword Documentation]([06_Dynamic_Programming.md](https://help.sap.com/docs/abap-cloud/abap-keyword/itab-system-class-cl-abap-diff)). A code snippet is available in the [Released ABAP Classes](22_Released_ABAP_Classes.md) cheat sheet.
- Using the [Table Comparison Tool](https://help.sap.com/docs/abap-cloud/abap-development-tools-user-guide/comparing-internal-tables-085ab2303ceb4478ad7958053c2ebeb3?locale=en-US&version=LATEST) in ADT.   

<p align="right"><a href="#top">⬆️ back to top</a></p>

### BDEF Derived Types (ABAP EML)

In the context of [ABAP RAP](https://help.sap.com/docs/abap-cloud/abap-keyword/abap-restful-application-programming-model), the operands of [ABAP EML](https://help.sap.com/docs/abap-cloud/abap-keyword/abap-eml) statements and parameters of [RAP handler methods](https://help.sap.com/docs/abap-cloud/abap-keyword/rap-handler-method) and [RAP saver methods](https://help.sap.com/docs/abap-cloud/abap-keyword/rap-saver-method) are mainly special messenger tables for passing data and receiving results or messages: [BDEF derived types](https://help.sap.com/docs/abap-cloud/abap-keyword/bdef-derived-type) - special ABAP types (internal tables and structures) that are tailor-made for RAP purposes.

```abap
"Example declarations
"For an EML create operation
DATA create_tab TYPE TABLE FOR CREATE entity.

"For an update operation
DATA update_tab TYPE TABLE FOR UPDATE entity.

"Type declaration using a BDEF derived type
TYPES der_typ TYPE TABLE FOR DELETE entity.
```

Find more information in the [ABAP for RAP: Entity Manipulation Language (ABAP EML)](08_EML_ABAP_for_RAP.md) ABAP cheat sheet.

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Creating Internal Tables Dynamically

Find more information in the [Dynamic Programming cheat sheet](06_Dynamic_Programming.md).

```abap
DATA(some_type) = 'STRING'.
DATA dataref TYPE REF TO data.

"Creating an internal table using a CREATE DATA statement
"by specifying the type name dynamically.
"In the example, a standard table with elementary line type
"and standard key is created.
CREATE DATA dataref TYPE TABLE OF (some_type).

TYPES: BEGIN OF demo_struc,
          comp1 TYPE c LENGTH 10,
          comp2 TYPE i,
          comp3 TYPE i,
        END OF demo_struc.

"Internal table with structured line type and empty key.
CREATE DATA dataref TYPE TABLE OF ('DEMO_STRUC') WITH EMPTY KEY.

"Using a globally available table type
CREATE DATA dataref TYPE ('STRING_TABLE').
```

<p align="right"><a href="#top">⬆️ back to top</a></p>

### System Field sy-tabix

The system field (i.e. a built-in data object that is filled depending on the context by the ABAP runtime framework) `sy-tabix` is used in various contexts and examples of the cheat sheet. It is of type `i`. The value of `sy-tabix` represents the line number in the table index of an internal table. `sy-tabix` contains the last line addressed using a primary or secondary table index. Note that it is set to 0 when accessed using a hash algorithm.

The following code snippet illustrates `sy-tabix` with `READ TABLE` statements.

```abap
DATA(it_std) = VALUE string_table( ( `A` ) ( `B` ) ( `C` ) ).
DATA it_so TYPE TABLE OF string WITH NON-UNIQUE KEY table_line.
it_so = VALUE #( ( `A` ) ( `B` ) ( `C` ) ).
DATA(it_hashed) = VALUE string_hashed_table( ( `A` ) ( `B` ) ( `C` ) ).
DATA it_std_sec_hashed_key TYPE TABLE OF string WITH EMPTY KEY WITH UNIQUE HASHED KEY sk COMPONENTS table_line.
it_std_sec_hashed_key = VALUE #( ( `A` ) ( `B` ) ( `C` ) ).

READ TABLE it_std INTO DATA(tline_std) WITH KEY table_line = `A`.
ASSERT sy-tabix = 1.

READ TABLE it_so INTO DATA(tline_so) WITH KEY table_line = `B`.
ASSERT sy-tabix = 2.

READ TABLE it_hashed INTO DATA(tline_hashed) WITH KEY table_line = `C`.
ASSERT sy-tabix = 0.

READ TABLE it_std_sec_hashed_key INTO DATA(tline_std_w_sk) WITH TABLE KEY sk COMPONENTS table_line = `C`.
ASSERT sy-tabix = 0.
```

The example in the expandable section highlights a potential pitfall when using the `sy-tabix` value. An internal table is looped over, checking for the presence of a specific value. If the value is found, the current table line is deleted. This process occurs twice: first, by using the `sy-tabix` value directly and second, by storing the `sy-tabix` value in a variable for later use. The issue arises when other statements intervene before you actually use the value. In this case, the `sy-tabix` might change due to those statements, leading to unintended results in the first loop.

<details>
  <summary>🟢 Click to expand for example code</summary>
  <!-- -->

<br>

```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.



CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.

    DATA(str_tab) = VALUE string_table( ( `a` ) ( `#` ) ( `c` ) ( `d` ) ( `e` )
                                        ( `f` ) ( `#` ) ( `h` ) ( `i` ) ( `#` ) ).

    DATA(str_tab_copy) = str_tab.
    DATA subrc TYPE sy-subrc.
    DATA(num) = 0.

    LOOP AT str_tab REFERENCE INTO DATA(dref).
      num += 1.
      out->write( |Loop pass: { num }| ).
      out->write( |sy-tabix: { sy-tabix }| ).
      IF dref->* CS `#`.
        DELETE str_tab INDEX sy-tabix.
        subrc = sy-subrc.
        out->write( |sy-subrc: { subrc }| ).
      ENDIF.
      out->write( `-------` ).
    ENDLOOP.
    out->write( str_tab ).

    out->write( |{ repeat( val = `-` occ = 50 ) }| ).

    str_tab = str_tab_copy.
    CLEAR num.
    DATA tabix TYPE sy-tabix.

    LOOP AT str_tab REFERENCE INTO dref.
      tabix = sy-tabix.
      num += 1.
      out->write( |Loop pass: { num }| ).
      out->write( |sy-tabix: { tabix }| ).
      IF dref->* CS `#`.
        DELETE str_tab INDEX tabix.
        subrc = sy-subrc.
        out->write( |sy-subrc: { subrc }| ).
      ENDIF.
      out->write( `-------` ).
    ENDLOOP.
    out->write( str_tab ).

  ENDMETHOD.
ENDCLASS.
```

</details>  

<p align="right"><a href="#top">⬆️ back to top</a></p>

### STEP Addition

- The optional `STEP` addition determines the step size and loop order for processing internal tables.
- It is available in the following contexts:
  - `LOOP AT`
  - `FOR` loops with constructor expressions using `VALUE` and `NEW`
  - `APPEND`
  - `INSERT`
  - `DELETE`
- The `STEP` addition expects a numeric expression, which must be an integer. It determines the step size. For example, a value of 2 means every second line. The step size must not be 0.
- The sign of the numeric expression determines the loop order: a positive sign means a forward loop, while a negative sign indicates a backward loop.
- If `STEP` is not specified, the implicit step size is 1, and the table category or the `USING KEY` addition determine the loop order.
- Combination options with other additions:
  - `FROM` and `TO`: Define index range conditions to process only a subset of table lines.
  - `WHERE`: When `WHERE` is used after `STEP`, the numeric value can only be 1 or -1.
- Note:
  - For backward processing regarding primary and secondary table keys and indexes:
    - Index tables: Starts at the highest index entry in the primary table index.
    - Hashed tables: Processes table lines in reverse order of insertion.
    - Secondary sorted key (specified with the `USING KEY` addition): Processes the secondary table index backwards starting with the highest index.
    - Secondary hashed key (also specified with the `USING KEY` addition): The behavior is the same as for hashed tables.
  - The `sy-tabix` value reflects the current line number.

The following code snippets illustrate the `STEP` addition in various contexts. Note that most of the snippets use the string table `itab` and the string `text` from the first example for demonstration purposes. Comments outline the effect of using the `STEP` addition with the content of the `text` variable.   

<table>

<tr>
<th> Context </th> <th> Code Snippet </th>
</tr>

<tr>
<td> 

`LOOP AT`

 </td>

 <td> 

``` abap
DATA(itab) = VALUE string_table( ( `A` ) ( `B` ) ( `C` ) ( `D` ) ( `E` )
                                 ( `F` ) ( `G` ) ( `H` ) ( `I` ) ( `J` ) ).
DATA text TYPE string.

"ABCDEFGHIJ
LOOP AT itab INTO DATA(wa) STEP 1.
  text &&= wa.
ENDLOOP.

CLEAR text.

"JIHGFEDCBA
LOOP AT itab INTO wa STEP -1.
  text &&= wa.
ENDLOOP.

CLEAR text.

"ACEGI
LOOP AT itab INTO wa STEP 2.
  text &&= wa.
ENDLOOP.

CLEAR text.

"JHFDB
LOOP AT itab INTO wa STEP -2.
  text &&= wa.
ENDLOOP.

CLEAR text.

"AEI
LOOP AT itab INTO wa STEP 4.
  text &&= wa.
ENDLOOP.

CLEAR text.
``` 

 </td>
</tr>

<tr>
<td> 

Combining `LOOP AT ... STEP ...` with further additions (`FROM`, `TO`, and `WHERE`)

 </td>

 <td> 

Note that these combination options are also possible for constructor expressions.

``` abap
"FROM/TO

"ACE
LOOP AT itab INTO wa FROM 1 TO 5 STEP 2.
  text &&= wa.
ENDLOOP.

CLEAR text.

"Note the behavior and logic when using FROM and TO. When
"performing a backward loop, the FROM value must be greater than or
"equal to the TO value. When performing a forward loop, the reverse
"logic applies.
LOOP AT itab INTO wa FROM 1 TO 5 STEP -2.
  text &&= wa.
ENDLOOP.

ASSERT text IS INITIAL.

"ECA
LOOP AT itab INTO wa FROM 5 TO 1 STEP -2.
  text &&= wa.
ENDLOOP.

CLEAR text.

"Only FROM (implicit processing up to the start/end)
"BDFHJ
LOOP AT itab INTO wa FROM 2 STEP 2.
  text &&= wa.
ENDLOOP.

CLEAR text.

"Only TO (implicit processing from the start/end)
"JHFD
LOOP AT itab INTO wa TO 4 STEP -2.
  text &&= wa.
ENDLOOP.

CLEAR text.

"WHERE condition combined with STEP
"Numeric value can only be 1 or -1. Other values cause errors.
"WHERE can only be positioned after the STEP addition.

"GDCA
LOOP AT itab INTO wa STEP -1 WHERE table_line CA `ACXYGZD`.
  text &&= wa.
ENDLOOP.

CLEAR text.

"The following example raises the ITAB_ILLEGAL_STEP_SIZE runtime error.
DATA minus_2 type i value -2.
"LOOP AT itab INTO wa STEP minus_2 WHERE table_line CA `ACXYGZD`.
"ENDLOOP.
``` 

 </td>
</tr>

<tr>
<td> 

Backward loops with hashed table

 </td>

 <td> 


``` abap
"Hashed tables: Table lines processed in reverse order in which they were inserted.
DATA(itab_h) = VALUE string_hashed_table( ( `A` ) ( `C` ) ( `E` ) ).
INSERT `D` INTO TABLE itab_h.
INSERT `B` INTO TABLE itab_h.

"BDECA
LOOP AT itab_h INTO wa STEP -1.
  text &&= wa.
ENDLOOP.

CLEAR text.

"Prior sorting
SORT itab_h ASCENDING.
"EDCBA
LOOP AT itab_h INTO wa STEP -1.
  text &&= wa.
ENDLOOP.

CLEAR text.
``` 

 </td>
</tr>

<tr>
<td> 

Backward loops with tables defining secondary table keys

 </td>

 <td> 


``` abap
TYPES: BEGIN OF s,
         comp1 TYPE i,
         comp2 TYPE string,
       END OF s.

TYPES ty_tab_so_sec TYPE TABLE OF s WITH EMPTY KEY
                                    WITH UNIQUE SORTED KEY sk COMPONENTS comp2.

DATA(itab_so_sec) = VALUE ty_tab_so_sec( ( comp1 = 1 comp2 = `C` )
                                         ( comp1 = 2 comp2 = `D` )
                                         ( comp1 = 3 comp2 = `A` )
                                         ( comp1 = 4 comp2 = `B` ) ).

"2D 1C 4B 3A
LOOP AT itab_so_sec INTO DATA(w) USING KEY sk STEP -1.
  text &&= |{ w-comp1 }{ w-comp2 } |.
ENDLOOP.

CLEAR text.

TYPES ty_tab_ha_sec TYPE TABLE OF s WITH EMPTY KEY
                                    WITH UNIQUE HASHED KEY sk COMPONENTS comp2.
DATA itab_ha_sec TYPE ty_tab_ha_sec.

INSERT VALUE #( comp1 = 2 comp2 = `D` ) INTO TABLE itab_ha_sec.
INSERT VALUE #( comp1 = 3 comp2 = `A` ) INTO TABLE itab_ha_sec.
INSERT VALUE #( comp1 = 4 comp2 = `B` ) INTO TABLE itab_ha_sec.
INSERT VALUE #( comp1 = 1 comp2 = `C` ) INTO TABLE itab_ha_sec.

"1C 4B 3A 2D
LOOP AT itab_ha_sec INTO w USING KEY sk STEP -1.
  text &&= |{ w-comp1 }{ w-comp2 } |.
ENDLOOP.

CLEAR text.
``` 

 </td>
</tr>

<tr>
<td> 

Using `STEP` in the context of `FOR` loops with `VALUE` and `NEW` constructor expressions

 </td>

 <td> 


``` abap
"VALUE
DATA(itab_for1) = VALUE string_table( FOR line IN itab STEP 2 ( line ) ).
"ACEGI
text = concat_lines_of( table = itab_for1 ).

CLEAR text.

DATA(itab_for2) = VALUE string_table( FOR line IN itab STEP -1 ( line ) ).
"JIHGFEDCBA
text = concat_lines_of( table = itab_for2 ).

CLEAR text.

"Other additions
DATA(itab_for3) = VALUE string_table( FOR line IN itab STEP -1 WHERE ( table_line CA `ACXYGZD` ) ( line ) ).
"GDCA
text = concat_lines_of( table = itab_for3 ).

CLEAR text.

DATA(itab_for4) = VALUE string_table( FOR line IN itab FROM 2 TO 6 STEP 2 ( line ) ).
"BDF
text = concat_lines_of( table = itab_for4 ).

CLEAR text.

"NEW
DATA(itab_for5) = NEW string_table( FOR line IN itab STEP 3 ( line ) ).
"ADGJ
text = concat_lines_of( table = itab_for5->* ).

CLEAR text.
``` 

 </td>
</tr>

<tr>
<td> 

`APPEND LINES OF ... STEP ...`

 </td>

 <td> 


``` abap
DATA itab_append LIKE itab.

APPEND LINES OF itab STEP 2 TO itab_append.

"ACEGI
text = concat_lines_of( table = itab_append ).

CLEAR text.

"Note: In this context, the numeric expression must be positive.
"The following APPEND statement commented out raises the ITAB_ILLEGAL_STEP_SIZE
"runtime error.
DATA num type i value -1.
"APPEND LINES OF itab STEP num TO itab_append.
``` 

 </td>
</tr>

<tr>
<td> 

`INSERT LINES OF ... STEP ...`

 </td>

 <td> 


``` abap
DATA itab_insert LIKE itab.

"Note: In this context, the numeric expression must be positive.
INSERT LINES OF itab STEP 4 INTO TABLE itab_insert.

"AEI
text = concat_lines_of( table = itab_insert ).

CLEAR text.
``` 

 </td>
</tr>

<tr>
<td> 

`DELETE ... STEP ...`

 </td>

 <td> 


``` abap
DATA itab_delete LIKE itab.
itab_delete = itab.

"Note: In this context, the numeric expression must be positive and
"WHERE cannot be used.
DELETE itab_delete STEP 3.

"BCEFHI
text = concat_lines_of( table = itab_delete ).

CLEAR text.
itab_delete = itab.

DELETE itab_delete FROM 2 TO 6 STEP 2.

"ACEGHIJ
text = concat_lines_of( table = itab_delete ).

CLEAR text.
``` 

 </td>
</tr>

</table>

<p align="right"><a href="#top">⬆️ back to top</a></p>

### Empty Standard Table Key

- It is recommended to always specify the primary table key explicitly. Using the standard key as the primary table key by mistake can lead to unexpected behavior when processing the table.
- In an internal table declaration like `DATA itab TYPE TABLE OF zdemo_abap_flsch.`, if an explicit table key is not specified, the standard table key is used by default. 
- In this case, all character and byte-like fields comprise the primary table key. This can lead to performance issues during key accesses, and it may also result in unintentionally working with an internal table that has an empty primary table key, especially when standard tables have a structured line type with all numeric components.
- The following example illustrates these aspects:
  - Two standard tables implicitly set the standard key as the primary table key. One table uses a structured type with only numeric components, resulting in an empty primary table key. The other table contains several numeric components along with one character-like type. A third table explicitly specifies an empty table key. Using RTTI (see the _Dynamic Programming_ cheat sheet for more information), the example demonstrates that the first and third tables have an empty primary table key. The second table, however, does not have an empty primary table key, as it includes at least one non-numeric component.
  - `SORT` and `READ TABLE` statements are applied to an internal table with an empty primary table key. To avoid syntax warnings - since it is statically determined that the table has an empty primary table key - dynamic programming is employed. The effects are as follows:
    - Sorting does not change the table.
    - The line read from the table is the first line, even though the `FROM` clause specifies a component value not present in that line.

To try the example out, create a demo class named `zcl_demo_abap` and paste the code into it. After activation, choose *F9* in ADT to execute the class. The example is set up to display output in the console.

```abap
CLASS zcl_demo_abap DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_oo_adt_classrun.
  PROTECTED SECTION.
  PRIVATE SECTION.
    METHODS has_empty_primary_key IMPORTING tab                  TYPE ANY TABLE
                                  RETURNING VALUE(has_empty_key) TYPE abap_boolean.
    METHODS get_key_components IMPORTING tab         TYPE ANY TABLE
                               RETURNING VALUE(keys) TYPE abap_keydescr_tab.
ENDCLASS.


CLASS zcl_demo_abap IMPLEMENTATION.
  METHOD if_oo_adt_classrun~main.

    out->write( `------ Example 1: Finding out about empty table key ------` ).
    out->write( |\n| ).

    "Structured type that includes several components of numeric types only.
    TYPES:
      BEGIN OF demo_struc1,
        comp1 TYPE i,
        comp2 TYPE i,
        comp3 TYPE decfloat34,
        comp4 TYPE decfloat16,
        comp5 TYPE p LENGTH 8 DECIMALS 2,
      END OF demo_struc1.

    "Structured type that includes several components of numeric types and one component with character-like type.
    TYPES:
      BEGIN OF demo_struc2,
        comp1 TYPE i,
        comp2 TYPE i,
        comp3 TYPE decfloat34,
        comp4 TYPE decfloat16,
        comp5 TYPE p LENGTH 8 DECIMALS 2,
        comp6 TYPE c LENGTH 3,
      END OF demo_struc2.

    "Internal tables that do not include an explicit table key specification.
    "The primary table key is implicitly the standard table key.
    DATA itab1 TYPE TABLE OF demo_struc1.
    DATA itab2 TYPE TABLE OF demo_struc2.

    "Note: The standard table key can also be specified explicitly.
    "The table is not used in the example.
    DATA itab_expl_std_key TYPE TABLE OF demo_struc1 WITH DEFAULT KEY.

    "Explicitly specifying an empty table key.
    DATA itab3 TYPE TABLE OF demo_struc1 WITH EMPTY KEY.

    "Using RTTI to determine if the tables' primary table key is empty and
    "retrieving the keys.

    DATA has_empty_key TYPE abap_boolean.
    DATA key_table TYPE abap_keydescr_tab.

    DO 3 TIMES.
      CASE sy-index.
        WHEN 1.
          has_empty_key = has_empty_primary_key( itab1 ).
          key_table = get_key_components( itab1 ).
        WHEN 2.
          has_empty_key = has_empty_primary_key( itab2 ).
          key_table = get_key_components( itab2 ).
        WHEN 3.
          has_empty_key = has_empty_primary_key( itab3 ).
          key_table = get_key_components( itab3 ).
      ENDCASE.

      out->write( |itab{ sy-index }:| ).
      out->write( |has_empty_key: "{ has_empty_key }"| ).
      IF key_table IS INITIAL.
        out->write( `key_table is initial` ).
      ELSE.
        out->write( data = key_table name = `key_table` ).
      ENDIF.
      out->write( |\n| ).
    ENDDO.

**********************************************************************

    out->write( |\n| ).
    out->write( `------ Example 2: Sorting and reading from tables based on the primary table key although the tables have an empty key ------` ).
    out->write( |\n| ).

    itab1 = VALUE #(
      ( comp1 = 1 comp2 = 10 comp3 = '1.2' comp4 = '2.34' comp5 = '1234.56' )
      ( comp1 = 2 comp2 = 20 comp3 = '2.3' comp4 = '3.45' comp5 = '2345.67' )
      ( comp1 = 5 comp2 = 50 comp3 = '5.6' comp4 = '6.78' comp5 = '5678.90' )
      ( comp1 = 6 comp2 = 60 comp3 = '6.7' comp4 = '7.89' comp5 = '6789.01' )
      ( comp1 = 7 comp2 = 70 comp3 = '7.8' comp4 = '8.90' comp5 = '7890.12' )
      ( comp1 = 3 comp2 = 30 comp3 = '3.4' comp4 = '4.56' comp5 = '3456.78' )
      ( comp1 = 4 comp2 = 40 comp3 = '4.5' comp4 = '5.67' comp5 = '4567.89' )
    ).

    DATA(itab1_copy) = itab1.

    "The following statement raises a syntax warning.
    "SORT itab1 DESCENDING.

    "Using dynamic programming to circumvent the syntax warning.
    FIELD-SYMBOLS <tab> TYPE ANY TABLE.
    ASSIGN itab1 TO <tab>.

    SORT <tab> DESCENDING.

    IF <tab> = itab1_copy.
      out->write( `The table content is identical` ).
    ELSE.
      out->write( `The table content is not identical` ).
    ENDIF.
    out->write( |\n| ).
    out->write( |\n| ).

    DATA(k) = VALUE demo_struc1( comp1 = 4 ).

    "The following statement raises a syntax warning.
    "READ TABLE itab1 FROM k USING KEY primary_key INTO DATA(wa).

    "Using dynamic programming to circumvent the syntax warning.
    READ TABLE itab1 FROM k USING KEY ('primary_key') INTO DATA(wa).
    out->write( data = wa name = `wa` ).
    out->write( |\n| ).

    itab2 = VALUE #(
        ( comp1 = 1 comp2 = 10 comp3 = '1.2' comp4 = '2.34' comp5 = '1234.56' comp6 = 'a' )
        ( comp1 = 2 comp2 = 20 comp3 = '2.3' comp4 = '3.45' comp5 = '2345.67' comp6 = 'e' )
        ( comp1 = 5 comp2 = 50 comp3 = '5.6' comp4 = '6.78' comp5 = '5678.90' comp6 = 'f' )
        ( comp1 = 6 comp2 = 60 comp3 = '6.7' comp4 = '7.89' comp5 = '6789.01' comp6 = 'b' )
        ( comp1 = 7 comp2 = 70 comp3 = '7.8' comp4 = '8.90' comp5 = '7890.12' comp6 = 'd' )
        ( comp1 = 3 comp2 = 30 comp3 = '3.4' comp4 = '4.56' comp5 = '3456.78' comp6 = 'g' )
        ( comp1 = 4 comp2 = 40 comp3 = '4.5' comp4 = '5.67' comp5 = '4567.89' comp6 = 'c' )
      ).

    SORT itab2 DESCENDING.
    out->write( data = itab2 name = `Sorting result:` ).
    out->write( |\n| ).

    DATA(k2) = VALUE demo_struc2( comp6 = 'd' ).
    READ TABLE itab2 FROM k2 USING KEY primary_key INTO DATA(wa2).
    out->write( data = wa2 name = `wa2` ).

  ENDMETHOD.

  METHOD has_empty_primary_key.
    DATA(table_descr) = CAST cl_abap_tabledescr( cl_abap_typedescr=>describe_by_data( tab ) ).
    DATA(keys) = table_descr->get_keys( ).
    DATA(primary_key) = keys[ 1 ].
    IF primary_key-key_kind = cl_abap_tabledescr=>keydefkind_empty OR primary_key-components IS INITIAL.
      RETURN abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD get_key_components.
    keys = CAST cl_abap_tabledescr( cl_abap_typedescr=>describe_by_data( tab ) )->key.
  ENDMETHOD.
ENDCLASS.
```

<p align="right"><a href="#top">⬆️ back to top</a></p>


## More Information
Topic [Internal Tables](https://help.sap.com/docs/abap-cloud/abap-keyword/internal-tables-itab) in the ABAP Keyword Documentation.

## Executable Example
[zcl_demo_abap_internal_tables](./src/zcl_demo_abap_internal_tables.clas.abap)

> [!NOTE] 
> - The executable example covers the following topics, among others: Creating, populating, reading from, sorting, modifying internal tables
> - The steps to import and run the code are outlined [here](README.md#-getting-started-with-the-examples).
> - [Disclaimer](./README.md#%EF%B8%8F-disclaimer)
