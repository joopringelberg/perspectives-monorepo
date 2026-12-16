-- Stadskamer v1.0. Cor Baars. 12/11/2026.
-- Updated to comply with the current DevDialog model-generation rules.
-- A municipal organisation where participants (people with a distance to the labour market)
-- join activities. An Ambassador builds a Route with each Participant. Activities take place at
-- Places and are organised as Meetings. A Guide registers who attended; attendance ends up
-- in the Participant's Dossier.
--
-- Dutch term      -> model name
-- Stadskamer Directeur -> Director
-- Plek            -> Place
-- Plekbeheerder   -> PlaceManager
-- Activiteit      -> Activity
-- Bijeenkomst     -> Meeting
-- Begeleider      -> Guide
-- Ambassadeur     -> Ambassador (in an AmbassadorOffice, his or her own space)
-- Deelnemer       -> Participant (a thing, not a user)
-- Route           -> Route
-- Dossier         -> Dossier
-- Aanmelding      -> Registration (a Participant signed up for an Activity through the Route)
-- Aanwezigen      -> Attendees (those who were present at a Meeting)

domain model://corbaars.nl#Stadskamer@1.0
  use sys for model://perspectives.domains#System
  use sk for model://corbaars.nl#Stadskamer

  -------------------------------------------------------------------------------
  ---- PREAMBLE
  -------------------------------------------------------------------------------
  state ReadyToInstall = exists sys:PerspectivesSystem$Installer
    on entry
      do for sys:PerspectivesSystem$Installer
        letA
          app <- create context StadskamerApp
          start <- create role StartContexts in sys:MySystem
        in
          bind_ app >> extern to start
          Name = "Stadskamer" for start

  on exit
    do for sys:PerspectivesSystem$Installer
      letA
        indexedcontext <- filter sys:MySystem >> IndexedContexts with filledBy (sk:MyStadskamer >> extern)
        startcontext <- filter sys:MySystem >> StartContexts with filledBy (sk:MyStadskamer >> extern)
      in
        remove context indexedcontext
        remove role startcontext

  aspect user sys:PerspectivesSystem$Installer

  -------------------------------------------------------------------------------
  ---- STADSKAMER APP (root)
  -------------------------------------------------------------------------------
  case StadskamerApp
    indexed sk:MyStadskamer
    aspect sys:RootContext
    external

    user Director = me
      perspective on Places
        only (CreateAndFill, Remove)
        props (PlaceName) verbs (Consult, SetPropertyValue)
      ---------------- NESTED CONTEXT PATTERN (Place) ----------------
      perspective on Places >> binding >> context >> Place$Director
        only (Create, Fill, Remove)
      perspective on Places >> binding >> context >> Place$PlaceManager
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      action CreatePlace
        letA
          place <- create context Place bound to Places
        in
          bind me to Place$Director in place >> binding >> context
          create role Place$PlaceManager in place >> binding >> context
      ---------------- END PATTERN ----------------

      perspective on AmbassadorOffices
        only (CreateAndFill, Remove)
        props (OfficeName) verbs (Consult, SetPropertyValue)
      ---------------- NESTED CONTEXT PATTERN (AmbassadorOffice) ----------------
      perspective on AmbassadorOffices >> binding >> context >> AmbassadorOffice$Director
        only (Create, Fill, Remove)
      perspective on AmbassadorOffices >> binding >> context >> AmbassadorOffice$Ambassador
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      action CreateAmbassadorOffice
        letA
          office <- create context AmbassadorOffice bound to AmbassadorOffices
        in
          bind me to AmbassadorOffice$Director in office >> binding >> context
          create role AmbassadorOffice$Ambassador in office >> binding >> context
      ---------------- END PATTERN ----------------

      -- The Director sees the names of the Participants, never their Dossiers.
      perspective on ParticipantList
        props (ParticipantName) verbs (Consult)

      screen "Stadskamer"
        tab "Stadskamer" default
          row
            table "Plekken" Places
          row
            table "Ambassadeurskantoren" AmbassadorOffices
          row
            table "Deelnemers" ParticipantList

    context Places (relational) filledBy Place
    context AmbassadorOffices (relational) filledBy AmbassadorOffice
    context ParticipantList = AmbassadorOffices >> binding >> context >> Dossiers

  -------------------------------------------------------------------------------
  ---- PLACE
  -------------------------------------------------------------------------------
  case Place
    external
      property PlaceName (mandatory, String)
        readableName
      property Address (String)

    user Director (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (PlaceName, Address) verbs (Consult)
      perspective on PlaceManager
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)

      screen "Plek"
        tab "Plek" default
          row
            form "Deze plek" External
          row
            form "Plekbeheerder" PlaceManager

    user PlaceManager (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (PlaceName, Address) verbs (Consult, SetPropertyValue)
      perspective on Activities
        only (CreateAndFill, Remove)
        props (ActivityName, Description) verbs (Consult, SetPropertyValue)
      action CreateActivity
        create context Activity bound to Activities

      screen "Plek"
        tab "Plek" default
          row
            form "Deze plek" External
          row
            table "Activiteiten" Activities

    -- Ambassadors need to see the Activities to put them in a Route.
    user Ambassadors = extern >> binder Places >> context >> AmbassadorOffices >> binding >> context >> AmbassadorOffice$Ambassador
      perspective on Activities
        props (ActivityName, Description) verbs (Consult)

      screen "Plek"
        tab "Plek" default
          row
            table "Activiteiten" Activities

    context Activities (relational) filledBy Activity

  -------------------------------------------------------------------------------
  ---- ACTIVITY
  -------------------------------------------------------------------------------
  case Activity
    external
      property ActivityName (mandatory, String)
        readableName
      property Description (String)

    -- Calculated user role: the PlaceManager of the Place this Activity belongs to.
    user PlaceManager = extern >> binder Activities >> context >> Place$PlaceManager
      perspective on External
        props (ActivityName, Description) verbs (Consult, SetPropertyValue)
      perspective on Meetings
        only (CreateAndFill, Remove)
        props (MeetingName, MeetingDate, DayPart) verbs (Consult, SetPropertyValue)
        -- The PlaceManager sees only whether a Meeting has taken place, not who attended.
        props (Status) verbs (Consult, SetPropertyValue)
      perspective on Meetings >> binding >> context >> Guide
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      action CreateMeeting
        letA
          meeting <- create context Meeting bound to Meetings
        in
          Status = "Planned" for meeting
          create role Guide in meeting >> binding >> context

      screen "Activiteit"
        tab "Activiteit" default
          row
            form "Deze activiteit" External
          row
            table "Bijeenkomsten" Meetings

    -- Calculated user role: the Ambassadors that may sign Participants up for this Activity.
    user Ambassadors = extern >> binder Activities >> context >> Place$Ambassadors
      -- Create/Fill only: they cannot read the Registrations of other Ambassadors.
      perspective on Registrations
        only (Create, Fill)

      screen "Activiteit"
        tab "Activiteit" default
          row
            table "Aanmeldingen" Registrations

    context Meetings (relational) filledBy Meeting
    context Registrations (relational) filledBy Dossier

  -------------------------------------------------------------------------------
  ---- MEETING
  -------------------------------------------------------------------------------
  case Meeting
    external
      property MeetingName (String)
        readableName
      property MeetingDate (Date)
      property DayPart (String)
        enumeration = ("Morning", "Afternoon")
      property Status (String)
        enumeration = ("Planned", "Took place")
      property ActivityName = extern >> binder Meetings >> context >> extern >> ActivityName

    state Planned = extern >> Status == "Planned"

    user Guide (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (MeetingName, MeetingDate, DayPart, ActivityName, Status) verbs (Consult)
        in context state Planned
          props (Status) verbs (SetPropertyValue)
          -- The "Afgerond" button: attendance is final afterwards.
          action Finish
            Status = "Took place"

      -- Participants that signed up for the Activity through their Route (names only).
      perspective on Registered
        props (ParticipantName) verbs (Consult)

      perspective on Attendees
        props (ParticipantName) verbs (Consult)
        in context state Planned
          only (Create, Fill, Remove)

      screen "Bijeenkomst"
        tab "Bijeenkomst" default
          row
            form "Deze bijeenkomst" External
          row
            table "Aangemeld voor de activiteit" Registered
          row
            table "Aanwezig" Attendees

    -- Calculated user role: the Ambassadors, so each can read the attendance of their own Participants.
    user Ambassadors = extern >> binder Meetings >> context >> Activity$Ambassadors
      perspective on External
        props (MeetingName, MeetingDate, DayPart, ActivityName, Status) verbs (Consult)
      perspective on OwnAttendees
        props (ParticipantName) verbs (Consult)

      screen "Bijeenkomst"
        tab "Bijeenkomst" default
          row
            form "Deze bijeenkomst" External
          row
            table "Aanwezig (eigen deelnemers)" OwnAttendees

    context Registered = extern >> binder Meetings >> context >> Registrations
    context Attendees (relational) filledBy Dossier
    context OwnAttendees = filter Attendees with binding >> binding >> context >> Dossier$Ambassador filledBy sys:Me

  -------------------------------------------------------------------------------
  ---- AMBASSADOR OFFICE (one per Ambassador)
  -------------------------------------------------------------------------------
  case AmbassadorOffice
    external
      property OfficeName (mandatory, String)
        readableName

    user Director (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (OfficeName) verbs (Consult)
      perspective on Ambassador
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      -- Names only: the Director never sees the content of a Dossier.
      perspective on Dossiers
        props (ParticipantName) verbs (Consult)

      screen "Ambassadeurskantoor"
        tab "Ambassadeurskantoor" default
          row
            form "Dit ambassadeurskantoor" External
          row
            form "Ambassadeur" Ambassador
          row
            table "Deelnemers" Dossiers

    user Ambassador (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on Dossiers
        only (CreateAndFill, Remove)
        props (ParticipantName) verbs (Consult, SetPropertyValue)
      ---------------- NESTED CONTEXT PATTERN (Dossier) ----------------
      perspective on Dossiers >> binding >> context >> Dossier$Ambassador
        only (Create, Fill, Remove)
      perspective on Dossiers >> binding >> context >> Participant
        only (Create)
      action NewParticipant
        letA
          dossier <- create context Dossier bound to Dossiers
        in
          bind currentactor >> binding to Dossier$Ambassador in dossier >> binding >> context
          create role Participant in dossier >> binding >> context
      ---------------- END PATTERN ----------------

      screen "Ambassadeurskantoor"
        tab "Ambassadeurskantoor" default
          row
            table "Deelnemers" Dossiers

    context Dossiers (relational) filledBy Dossier

  -------------------------------------------------------------------------------
  ---- DOSSIER (one per Participant)
  -------------------------------------------------------------------------------
  case Dossier
    external
      property ParticipantName (mandatory, String)
        readableName

    user Ambassador (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (ParticipantName) verbs (Consult, SetPropertyValue)
      perspective on Participant
        props (FullName) verbs (Consult)
        props (ContactDetails, DateOfBirth, Note) verbs (Consult, SetPropertyValue)
      -- The Route: pick Activities the Participant wants to join.
      perspective on Route
        only (Create, Fill, Remove)
        props (ActivityName, Description) verbs (Consult)
      perspective on Route >> binding >> context >> Activity$Registrations
        only (Create, Fill, Remove)
      perspective on Attendance
        props (MeetingName, MeetingDate, DayPart, ActivityName) verbs (Consult)

      screen "Dossier"
        tab "Dossier" default
          row
            form "Dit dossier" External
          row
            form "Deelnemer" Participant
          row
            table "Route" Route
          row
            table "Aanwezigheid" Attendance

    thing Participant
      property FullName = extern >> ParticipantName
      property ContactDetails (String)
      property DateOfBirth (Date)
      property Note (String)

    context Route (relational) filledBy Activity
      -- Choosing an Activity registers the Participant with that Activity,
      -- so the Guide of its Meetings can see the Participant.
      state Chosen = exists binding
        on entry
          do for Dossier$Ambassador
            letA
              registration <- create role Activity$Registrations in binding >> context
            in
              bind_ currentcontext >> extern to registration

    -- Meetings of the Route that have taken place and where this Participant was registered as present.
    context Attendance = filter extern >> binder Activity$Registrations >> binder Meeting$Attendees >> context >> extern with Status == "Took place"
