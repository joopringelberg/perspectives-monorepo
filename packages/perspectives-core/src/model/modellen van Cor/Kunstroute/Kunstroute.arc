-- Kunstroute v1.0. Copilot. 02/12/2026.
-- Art lovers organise events and share photographs of works exhibited at home.

domain model://joopringelberg.nl#Kunstroute@1.0
  use sys for model://perspectives.domains#System
  use kr for model://joopringelberg.nl#Kunstroute

  -------------------------------------------------------------------------------
  ---- PREAMBLE
  -------------------------------------------------------------------------------
  state ReadyToInstall = exists sys:PerspectivesSystem$Installer
    on entry
      do for sys:PerspectivesSystem$Installer
        letA
          app <- create context KunstrouteApp
          start <- create role StartContexts in sys:MySystem
        in
          bind_ app >> extern to start
          Name = "Kunstroute" for start

  on exit
    do for sys:PerspectivesSystem$Installer
      letA
        indexedcontext <- filter sys:MySystem >> IndexedContexts with filledBy (kr:MyKunstroute >> extern)
        startcontext <- filter sys:MySystem >> StartContexts with filledBy (kr:MyKunstroute >> extern)
      in
        remove context indexedcontext
        remove role startcontext

  aspect user sys:PerspectivesSystem$Installer

  -------------------------------------------------------------------------------
  ---- KUNSTROUTE APP
  -------------------------------------------------------------------------------
  case KunstrouteApp
    indexed kr:MyKunstroute
    aspect sys:RootContext

    user EventCreator = me
      perspective on External
        props (Name) verbs (Consult, SetPropertyValue)
      perspective on Events
        only (CreateAndFill)
        props (EventName, EventDate) verbs (Consult)
      perspective on Events >> binding >> context >> ArtEvent$Coordinator
        only (Create, Fill)
      perspective on Events >> binding >> context >> ArtEvent$Participants
        only (Create, Fill)
      action CreateEvent
        letA
          event <- create context ArtEvent bound to Events
        in
          bind me to ArtEvent$Coordinator in event >> binding >> context
          bind me to ArtEvent$Participants in event >> binding >> context

      screen "Kunstroute"
        who
        what
          row
            form "Deze kunstroute" External
          row
            table "Evenementen" Events
        where
          Events
            master
            detail

    context Events (relational) filledBy ArtEvent

  -------------------------------------------------------------------------------
  ---- ART EVENT
  -------------------------------------------------------------------------------
  case ArtEvent
    external
      property EventName (mandatory, String)
        readableName
      property EventDate (Date)

    user Coordinator (mandatory) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (EventName, EventDate) verbs (Consult, SetPropertyValue)
      perspective on Participants
        only (Create, Fill)
        props (FirstName, LastName) verbs (Consult)
      perspective on Participations
        only (CreateAndFill)
        props (ParticipationName, Address) verbs (Consult)
      perspective on Participations >> binding >> context >> Participation$Owner
        only (Create, Fill)
        props (FirstName, LastName) verbs (Consult)
      perspective on Participations >> binding >> context >> Participation$Artworks
        props (ArtworkName, Description, Photo) verbs (Consult)
      action PrepareParticipation
        letA
          participation <- create context Participation bound to Participations
        in
          create role Participation$Owner in participation >> binding >> context

      screen "Evenement"
        who
          Participants
            master
            detail
        what
          row
            form "Dit evenement" External
          row
            table "Deelnemers" Participants
          row
            table "Deelnames" Participations
        where
          Participations
            master
            detail

    user Participants (relational) filledBy (sys:TheWorld$PerspectivesUsers + sys:SocialEnvironment$Persons)
      perspective on External
        props (EventName, EventDate) verbs (Consult)
      perspective on Participants
        props (FirstName, LastName) verbs (Consult)
      perspective on Participations
        props (ParticipationName, Address) verbs (Consult)
      perspective on Participations >> binding >> context >> Participation$Owner
        props (FirstName, LastName) verbs (Consult)
      perspective on Participations >> binding >> context >> Participation$Artworks
        props (ArtworkName, Description, Photo) verbs (Consult)

      screen "Evenement"
        who
          Participants
            master
            detail
        what
          row
            form "Dit evenement" External
          row
            table "Deelnemers" Participants
          row
            table "Deelnames" Participations
        where
          Participations
            master
            detail

    context Participations (relational) filledBy Participation

  -------------------------------------------------------------------------------
  ---- PARTICIPATION
  -------------------------------------------------------------------------------
  case Participation
    external
      property ParticipationName (mandatory, String)
        readableName
      property Address (String)

    user Owner (mandatory) filledBy ArtEvent$Participants
      perspective on External
        props (ParticipationName, Address) verbs (Consult, SetPropertyValue)
      perspective on Artworks
        only (Create, Remove)
        props (ArtworkName, Description, Photo) verbs (Consult, SetPropertyValue)

      screen "Deelname"
        who
        what
          row
            form "Deze deelname" External
          row
            table "Kunstwerken" Artworks
        where

    user EventParticipants = extern >> binder Participations >> context >> ArtEvent$Participants
      perspective on External
        props (ParticipationName, Address) verbs (Consult)
      perspective on Artworks
        props (ArtworkName, Description, Photo) verbs (Consult)

      screen "Deelname"
        who
        what
          row
            form "Deze deelname" External
          row
            table "Kunstwerken" Artworks
        where

    thing Artworks (relational)
      property ArtworkName (mandatory, String)
        readableName
      property Description (String)
      property Photo (File)
