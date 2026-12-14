domain model://test.local#OriginFilteredPerspectiveSync@1.0
  use sys for model://perspectives.domains#System
  case Meeting
    aspect sys:RootContext
    external
      property Enabled (Boolean)
      property Marker (String)
    user Manager filledBy sys:TheWorld$PerspectivesUsers
      perspective on Manager
        only (Create, Fill)
      perspective on extern
        props (Enabled, Marker) verbs (SetPropertyValue)
      perspective on Audience
        all roleverbs
      perspective on Attendees
        all roleverbs
        props (Eligible, EndDate) verbs (SetPropertyValue)
      perspective on Participant
        all roleverbs
        props (Eligible, Secret, Shared) verbs (SetPropertyValue)
    user Audience (relational) filledBy sys:TheWorld$PerspectivesUsers
      perspective on Manager
        props (FirstName) verbs (Consult)
      perspective on extern
        props (Enabled, Marker) verbs (Consult)
      perspective on OriginDossiers
        props (EndDate) verbs (Consult)
      perspective on PrivateParticipants
        props (Shared) verbs (Consult)
      perspective on Participant
        props (Secret) verbs (Consult)
    user Participant (relational) filledBy sys:TheWorld$PerspectivesUsers
      property Secret (Boolean, selfonly)
      property Eligible (Boolean)
      property Shared (String)
      perspective on Participant
        props (Secret) verbs (Consult, SetPropertyValue)
    context Attendees (relational) filledBy Dossier
    thing OriginDossiers = (filter Attendees with (Eligible == origin >> extern >> Enabled)) >> binding
    user PrivateParticipants = filter Participant with Eligible
  case Dossier
    external
      property Eligible (Boolean)
      property EndDate (String)
