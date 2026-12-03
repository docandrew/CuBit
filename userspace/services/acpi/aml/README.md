# AML core

This is the CuBit AML interpreter: the namespace, values, the execution
machine, and the operators. It replaces `lib/aml_execute*` and
`lib/aml_namespace*`.

**Goals:**
- execution speed equal to or better than ACPICA on the same AML (`tests/aml-bench`);
- ASLTS conformance equal to ACPICA's, counted per test (`tests/acpi-aslts-corpus`);
- every unit SPARK-proved free of runtime errors (level 2, zero unproved), so the service runs with `-gnatp`.

**Sizing:** capacities are chosen at run time, not at build time.

- `AML.Core` is generic in its four capacities (objects, namespace nodes, byte granules, element granules).
- A service instantiates it once, with `AML.Core.Objects` and the other children, typically inside its start-up procedure with sizes computed from its tables or manifest.
- Inside an instance every index subtype is ranged to its pool, so indexing needs no precondition and no run-time check.
- `tests/aml-machine/proof/` instantiates the core at imported capacities the prover cannot see, so one proof covers every size.
- There is one instance per program and instances are never nested; capacities are the only formals.

## Units

| Unit | Holds |
|---|---|
| `AML` | Size-independent types: `Value_Kind`, `Name_Segment`, capacity ranges. |
| `AML.Core` | The instance: index subtypes and `Value`, the operand every operator consumes and produces. |
| `AML.Core.Heap` | Payload storage for String/Buffer bytes and Package elements. |
| `AML.Core.Objects` | Pool of reference-counted objects (String, Buffer, Package, Reference, and named-object payloads). |
| `AML.Space` | Namespace nodes, (parent, name) hash, owner tags. |
| `AML.Parse` | PkgLength, NameString and opcode reading over a borrowed table view. |
| `AML.Operators` | Pure integer/string/buffer operators, built on the existing proved helpers in `lib/` (`AML_Integers`, `AML_Coercions`, `AML_Concatenation`, ...). |
| `AML.Machine` | The execution loop: operand stack, control stack, call frames. |
| `AML.Fields` | Field/BankField/IndexField/BufferField access through `AML_Field_*` and the provider protocol. |
| `AML.Sync` | Mutex, Event, Sleep/Stall, Timer, Global Lock. |
| `AML.Loader` | DefinitionBlock load, module-level code, Load/LoadTable/Unload. |

## Data model

- **A `Value` is a small plain record** (kind, 64-bit integer, object index, node index). Integers are immediate: arithmetic never allocates.
- **Strings, Buffers and Packages are pool objects** with a reference count. Their payloads live in `AML.Heap`, which has size-class free lists. Allocation and release cost is proportional to the object, never to the store.
  - There is no tracing collector and no root census.
  - A reference cycle (a Package holding a reference to itself) leaks until its owner (table or method) is unloaded, as in ACPICA.
- **Failure atomicity is construct-then-publish.** An operator builds its result fully, then stores it with one write. If it fails, it releases only what it built. Nothing ever snapshots or copies the whole store.
- **Namespace nodes** are an array with parent/child/sibling links and a (parent, name-segment) open hash, so lookup is O(1).
  - A node holds its object as a `Value`.
  - Every node carries an owner: a table, or a method invocation. Method-local objects are deleted when the method returns.
  - Unload deletes a table's nodes.
- **Method bodies are never copied.** A method object records (table, offset, length) into the immutable copied table, and the machine reads opcodes in place.

## Machine

AML is prefix-encoded, so evaluating an expression is naturally recursive. The machine uses explicit stacks instead, sized once at service start:

- the **operand stack** holds `Value`s;
- the **operator stack** holds pending operators with their argument counts and targets;
- the **control stack** holds If/While/Else blocks and call frames (Args, Locals, return point).

One loop dispatches on the opcode byte. Native stack use is constant, every depth limit is a proved bound rather than a run-time crash, and a method call costs a frame push, not a Run.

**Name resolution.** A name resolves once per evaluation, to a node. When a name in operand position resolves to a method, the method's argument count decides how many operands follow, exactly as in ACPICA.

## Proof

Each unit is proved at level 2 with zero unproved checks.

- **Safety by type:** wherever possible, safety comes from types: ranged indexes, and predicates on heap blocks and payloads.
- **Contracts:** only genuine relations are contracts, and ghost code is avoided.
- **Run-time checks:** these appear only where hostile input (the firmware's AML) enters.

The machine's invariants are stated over the record:

- stack depths stay within capacity;
- every live object index is in range and has a nonzero count;
- the free lists are well-formed;
- the hash chains reach only live nodes.

**Not proved:** that a reference count equals its number of holders. The pool keeps one guard against dropping a count that is already zero.
