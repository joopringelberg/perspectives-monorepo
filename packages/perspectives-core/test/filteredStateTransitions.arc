domain model://test.local#FilteredState@1.0
  case Meeting
    external
      property Today (Date)
      property Enabled (Boolean)
    user Viewer
      state Expires = context >> extern >> Today >= Latest - 7 days
      property Latest = (filter context >> Attendees with Eligible) >> EndDate >>= maximum
    user PlainObserver
      perspective on PlainDossiers
        props (EndDate) verbs (Consult)
    user OriginObserver
      perspective on OriginDossiers
        props (EndDate) verbs (Consult)
    user PrivateObserver
      perspective on SelectedParticipants
        props (Shared) verbs (Consult)
      perspective on Participant
        props (Secret) verbs (Consult, SetPropertyValue)
    user CalculatedPrivateObserver
    user CalculatedObserver = CalculatedPrivateObserver
      perspective on Participant
        props (Shared) verbs (Consult)
    user Participant (relational)
      property Secret (Boolean, selfonly)
      property Eligible (Boolean)
      property Shared (String)
      state HasSecret = Secret
      perspective on Participant
        selfonly
        props (Secret) verbs (Consult)
    context Attendees (relational) filledBy Dossier
    thing PlainDossiers = (filter Attendees with Eligible) >> binding
    thing OriginDossiers = (filter Attendees with (Eligible == origin >> extern >> Enabled)) >> binding
    user SelectedParticipants = filter Participant with Eligible
  case Dossier
    external
      property Eligible (Boolean)
      property EndDate (Date)
