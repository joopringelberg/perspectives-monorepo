# Handling provenance problems: a guide for model authors

Provenance lets a receiving peer verify not just who signed a property change,
but why that author was allowed to change that particular object.

The modelling goal is to align three things: **who may write, who should read,
and which relationships those readers need to verify the writer's authority**.
Do not treat removing a warning as a goal in itself.

## PropertyProvenanceBindingUnverifiable

### What the warning means

In plain language:

> These readers receive property changes, but may be unable to reconstruct why
> the writer is authorized to make them. A binding needed to establish that
> authority has no guaranteed synchronizing path to those readers.

The warning identifies:

- The properties being changed.
- The writer's user role and the perspective granting write permission.
- The readers affected by the evidence problem and, when identifiable, the
  perspective objects through which they receive the properties.
- The role whose binding is needed.
- Whether that binding is used in the calculation identifying the writer, the
  perspective query identifying the objects it may modify, or both.

Names are abbreviated to their last two segments, such as `Route$Begeleider`,
`Activity$Organizer` and `RoleWithName$Name`. Properties on External roles retain
their context too: `Activity$External$Name`, rather than the ambiguous
`External$Name`. An External role itself is displayed as `Activity$External`.
The underlying identifiers are unchanged.

For example, `Route$Begeleider (perspective on 'MyActivities')` tells you where
to find the reader's access to the property. When multiple perspectives receive
the affected properties, their objects are listed together. The compiler matches
the receiving queries to their source perspectives; when that metadata is absent
(for example, in older compiled dependencies), it reports
`perspective object unavailable` rather than guessing.

The missing binding can also occur inside a filter in either query. This warning
is therefore not limited to calculated writers, and it does not necessarily mean
that the reader does not know the writer's identity.

This is a conservative compile-time diagnostic. "May be unable" is important:
some installations might already have the evidence through other relationships.
Conversely, removing the warning does not prove that every required instance will
be present at runtime.

### When the calculated reader selects the writer

A calculated reader can select the writer through the inverse of the very
relationship used to reach the changed object. For example, Activity.Organizer
writes Datum through its perspective on Bijeenkomsten, while the meeting's reader
is:

```arc
user Organizer = extern >> binder Bijeenkomsten >> context >> Organizer
```

This selects the hosting activity's Organizer, not an independent reader. The
checker excludes this reader from binding warnings concerning only the writer's
calculation when it receives the properties through its own External role.
Ordinary readers are still checked. A different target relationship, a union with
other readers, a perspective on other meeting instances, or merely a matching role
name or result type does not qualify. Object-query dependencies and indexed lookups
are not exempted. This refinement changes diagnostics, not runtime authorization.

### Worked example: an activity's name and its organizer

This example uses the
[Stadskamers model](../src/model/variousmodels/stadskamers@7.0.arc).
The relationships below describe the version discussed here; consult the current
model before applying the proposed repair.

Both `Route.Deelnemer` and `Route.Begeleider` have:

```arc
perspective on MyActivities
  props (Name) verbs (Consult)
```

In Route, the calculated context role is:

```arc
context MyActivities = Deelnemer >> binder Activity$ActiviteitDeelnemer >> context >> extern
```

The readers therefore reach the activity through its participant:

```text
Route.Deelnemer
  -- binder Activity.ActiviteitDeelnemer --> activity participation role
  -- context --> Activity
  -- extern --> Activity.External
```

`Name` is supplied by the `sys:RoleWithName` aspect on `Activity.External`.
The warning can consequently name `RoleWithName$Name`, although the
concrete instance storing the value is the activity's External role.

The activity's writer is calculated differently:

```arc
user Organizer (default) = extern >> binder Activities >> context >> Regisseur
  perspective on External
    props (Name, Description, Weekday, StartTime, EndTime, Kind) verbs (Consult, SetPropertyValue)
```

Starting from the activity, this query reaches:

```text
Activity.External
  -- binder Kamer.Activities --> the hosting Activities role
  -- context --> Kamer
  -- Regisseur --> the roles acting as Organizer
```

To verify an Organizer-authored name change, the reader must be able to establish:

> This activity fills an Activities role in this Kamer, whose Regisseur is the
> Organizer through whom the author is allowed to make the change.

The readers already know the activity. What they lack a guaranteed path for is
the **binding from Kamer.Activities to Activity.External**.

This distinction is essential:

- Knowing the filler instance is not the same as knowing which role it fills.
- Seeing an activity's name does not automatically reveal its hosting Kamer.
- Knowing the writer's identity does not by itself establish authority over this
  particular activity.

The authority bundle accompanying a property change supplies selected evidence:
the subject's filler chain, the object's filler chain as far as property storage,
and construction of the evaluation context. It does not automatically supply
every intermediate relationship traversed by an authority query. The Activities
binding in this example is one such relationship.

### A procedure for handling the warning

#### 1. Confirm the model and make the warning concrete

Recompile the intended model version with the intended dependencies. For each
warning, write down:

| Question | Answer in this example |
|---|---|
| Which property changes? | The activity's Name, inherited from RoleWithName |
| Who may change it? | Activity.Organizer |
| Through which perspective? | External |
| Who receives it? | Route.Begeleider and Route.Deelnemer |
| Which binding is missing? | Kamer.Activities to the activity's External role |
| Why is it needed? | To establish the calculated Organizer's authority |

Draw the reader's route to the data separately from the writer's authority route.
Do not assume that reaching the same resource implies knowing the same
relationships.

#### 2. Decide whether the writer should have this permission

Ask whether each property genuinely belongs to this role's responsibilities.
Check inherited permissions as well as locally declared ones.

In this example, Organizer manages the activity's description, schedule and
participants. Allowing it to edit the activity's name is consistent with that
responsibility. The model also deliberately makes the Kamer's Regisseurs its
Organizers.

If naming were instead reserved for a different role, removing Organizer's
write permission for Name could be the right repair. Do not remove intended
authority solely to silence the warning. Hiding a screen field does not remove
the permission granted by a perspective.

#### 3. Review each reader independently

Find the perspective that makes each listed reader receive the property. Ask:

- Does this reader need the information?
- Does the query select the intended instances?
- Is the scope unnecessarily broad?

Here both the participant and the accompanying worker need the names of the
participant's activities. Their existing readership should be preserved.

Readers sharing an aspect property are not necessarily readers of the same
concrete resource. When a receiver looks unrelated, investigate its actual
query and property storage before adding permissions.

#### 4. Prefer a useful, narrowly scoped evidence path

If writer and reader are both intentional, consider which domain relationship
the reader should reasonably know. Prefer making useful information available
over adding an unexplained technical perspective.

For this example, a useful question is:

> Who organizes the activities I attend, or those attended by the participant
> I support?

A candidate addition under **each** of Route.Deelnemer and Route.Begeleider is:

```arc
perspective on MyActivities >> context >> Organizer
  props (FirstName, LastName) verbs (Consult)
```

This traverses the Organizer calculation, including the Activities binding.
It is the **relationship traversal**, not the FirstName and LastName values,
that supplies the authority evidence. Consulting the names makes the perspective
useful to people; consider presenting them meaningfully in the route interface.

This is a proposed repair to compile and verify, not a guarantee of runtime
success. Another model may need a different path, or a redesign placing authority
in the shared target context instead.

#### 5. Check disclosure and keep permissions minimal

Before adding the perspective, consider what relationships and information it
reveals. In this example, organizer names for the participant's activities are a
narrower disclosure than all employees or all activities in every Kamer.

Use explicit Consult permissions for the information needed. Do not grant Create,
Fill or other mutation permissions simply to make authority evidence available.
Also check that the chosen path supplies the required binding, rather than only
an instance or an unrelated property.

#### 6. Recompile, then verify between peers

After changing the model:

1. Recompile and check whether the intended readers disappear from this warning.
2. Inspect other provenance warnings; the new path may expose another missing
   dependency rather than complete the proof.
3. Use separate peers to verify that a writer's change reaches an intended reader
   and is accepted, without relying on unrelated local data already present.
4. Check relevant relationship changes, such as a changed Regisseur or Activities
   binding, as well as initial synchronization.
5. Confirm that unintended readers receive neither the data nor unnecessary
   authority relationships.

Record the decision briefly: **writer -> property -> readers -> required
evidence -> chosen repair**. If the warning is retained intentionally, record the
assumption and its limitations instead of treating it as resolved.

### Pitfalls to avoid

- Removing useful readership or legitimate write authority merely to clear the
  warning list.
- Equating "the reader knows this activity" with "the reader knows the binding
  connecting this activity to its Kamer".
- Assuming that a perspective granted to one user role automatically applies to
  another because the same person fills both.
- Assuming a perspective on selected route locations proves which location
  actually hosts each activity.
- Exposing a whole collection when a path scoped to the reader's own activities
  is sufficient.
- Treating a warning-free compilation as a substitute for peer synchronization
  testing.

For the runtime evidence rules and the other provenance warning categories, see
[Delta ordering: compile-time check of provenance paths](delta-ordering.md).

## Choosing which warnings to display

The ARC editor's **Live diagnostics** section has two independent options,
both off by default:

- **Show informational provenance warnings** shows warnings such as
  `CalculatedRoleAuthorityUnverifiable`. These concern role-operation authority,
  which is not currently enforced through property-provenance verification.
- **Show Onlooker provenance warnings and readers** shows receivers whose user
  role ultimately permits only Onlookers. With this option off, Onlooker entries
  are removed from mixed warnings; ordinary receivers remain visible. A role
  permitting both Onlookers and ordinary users is retained.

The options update live warnings and editor markers immediately. They do not
change compilation, saved ArcFeedback, or transaction acceptance. Hidden warnings
have not been fixed: enable the options when investigating the complete model.
Older PDRs without receiver metadata cannot safely filter Onlooker entries.
