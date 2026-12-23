-- Stadskamers
-- Copyright (C) 2025, 2026 Joop Ringelberg
-- All rights reserved.
-- Unauthorized copying, redistribution, or commercial use is prohibited without written permission.

domain model://joopringelberg.nl#Stadskamers@7.0
  use sys for model://perspectives.domains#System
  use sk for model://joopringelberg.nl#Stadskamers
  use bs for model://perspectives.domains#BrokerServices
  use utl for model://perspectives.domains#Utilities
  use sensor for model://perspectives.domains#Sensor
  
  -------------------------------------------------------------------------------
  ---- SETTING UP
  -------------------------------------------------------------------------------
  state ReadyToInstall = exists sys:PerspectivesSystem$Installer
    on entry
      do for sys:PerspectivesSystem$Installer 
        letA
          -- We must first create the context and then later bind it. 
          -- If we try to create and bind it in a single statement, 
          -- we find that the Installer can just create RootContexts
          -- as they are the allowed binding of StartContexts.
          -- As a consequence, no context is created.
          couchdbapp <- create context StadskamersApp
          start <- create role StartContexts in sys:MySystem
        in
          -- Being a RootContext, too, Installer can fill a new instance
          -- of StartContexts with it.
          bind_ couchdbapp >> extern to start 
          Name = "Stadskamer App" for start

  on exit
    do for sys:PerspectivesSystem$Installer
      letA
        indexedcontext <- filter sys:MySystem >> IndexedContexts with filledBy (sk:MyStadskamerApp >> extern)
        startcontext <- filter sys:MySystem >> StartContexts with filledBy (sk:MyStadskamerApp >> extern)
      in
        remove context indexedcontext
        remove role startcontext

  aspect user sys:PerspectivesSystem$Installer
  -------------------------------------------------------------------------------
  ---- INDEXED CONTEXT
  -------------------------------------------------------------------------------
  -- The INDEXED context sk:MyStadskamerApp is the starting point containing all Stadskamers.
  case StadskamersApp
    indexed sk:MyStadskamerApp
    aspect sys:RootContext
    external
    
    -- the exit is triggered on removing a role instance of StartContexts
    on exit
      do for Manager
        delete context bound to Stadskamers

    user Manager (default) = me
      perspective on Stadskamers
        only (CreateAndFill, RemoveContext, DeleteContext)
        props (Name) verbs (Consult)
      perspective on Stadskamers >> binding >> context >> Administrators
        only (Create, Fill)

      action CreateStadskamer
        letA
          stadskamer <- create context Stadskamer bound to Stadskamers
        in
          bind me to Administrators in stadskamer >> binding >> context
      
      screen
        who
        what
          row
            markdown <### Dit is de Stadskamer App 
                      Hier kun je Stadskamer-organisaties aanmaken en beheren. 
                      Maak een organisatie aan met [[action: CreateStadskamer|Nieuwe Stadskamer]].
                      Je wordt dan automatisch Beheerder van de nieuwe organisatie.
                      Je kunt vier rollen spelen:
                      
                      * **Deelnemer**: als je een Stadskamer bezoekt voor zijn activiteiten.
                      * *Ervaringsdeskundige* (deze rol is er nog niet in de app): als je een Stadskamer bezoekt om te helpen bij de activiteiten.
                      * **Medewerker**: als je in dienst bent bij een Stadskamer.
                      * **Beheerder**: als je de app inricht voor een specifieke Stadskamer.
                      
                      Kies in het menu linksboven de rol die je wilt spelen. Het scherm past zich aan de rol aan.
                      >
        where
          Stadskamers
            master
              only (RemoveContext, DeleteContext)
            detail

    user Deelnemer = me
      perspective on MyRoutes
        props (Name) verbs (Consult)
      screen
        who
        what
          row
            markdown <### Dit is de Stadskamer App 
                      Dit is jouw Stadskamer app. Onder *Waar*, hoofdje *Routes* zie je jouw route.
                      >
        where
          MyRoutes
            master
            detail

    user Medewerker = me
      perspective on Stadskamers
        props (Name) verbs (Consult)
            
      perspective on MyCases
        props (Name) verbs (Consult)

      screen
        who
        what
          row
            markdown <### Dit is de Stadskamer App 
                      Je bent medewerker van een Stadskamer-organisatie.
                      Onder *Waar*, hoofdje *Stadskamers* zie je de Stadskamer waar je werkt.
                      Onder *Wat*, hoofdje *Mijn caseload* zie je de routes die je begeleidt.
                      >
        where
          Stadskamers
            master
            detail
          MyCases
            master
            detail


    context Stadskamers (relational) filledBy Stadskamer
    
    context MyRoutes = me >> binder Deelnemer >> context >> extern
    context MyCases =  me >> binder Begeleider >> context >> extern

  ----------------------------------
  case Stadskamer
    external
      aspect sys:RoleWithName
      -- Add this Stadskamer instance to the App when it is received from a peer.
      state StadskamerReceived = 
        (not exists filter sk:MyStadskamerApp >> Stadskamers with filledBy origin) 
          and (exists filter context >> Employees with filledBy me)
        perspective of Employees
          perspective on extern >> binder Stadskamers
            only (CreateAndFill)
        perspective of Administrators
          perspective on extern >> binder Stadskamers
            only (CreateAndFill)
        on entry
          do for Employees
            bind origin to Stadskamers in sk:MyStadskamerApp
          do for Administrators
            bind origin to Stadskamers in sk:MyStadskamerApp
    
    aspect user sys:SortedRoleInitializer
    
    -- This role creates locations and employees. It should also be a Bespoke database owner.
    user Administrators (relational) filledBy (sys:SocialEnvironment$Persons + sys:TheWorld$PerspectivesUsers)
      perspective on External
        props (Name) verbs (Consult, SetPropertyValue)
      perspective on Administrators
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      
      perspective on Employees
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      
      perspective on HRmedewerker
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)

      perspective on Kamers
        only (CreateAndFill, Remove, RemoveContext)
        props (Name) verbs (Consult, SetPropertyValue)
      
      perspective on Ambassadeurs
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      
      perspective on Meekijker
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      
      perspective on Participatieladder
        only (Create, Fill, Remove)
        props (Trede, sys:SortedRole$Index) verbs (Consult, SetPropertyValue, RemovePropertyValue)
      
      perspective on RedenNietGestart
        only (Create, Fill, Remove)
        props (Reden, sys:SortedRole$Index) verbs (Consult, SetPropertyValue, RemovePropertyValue)
      
      perspective on Woonsituatie
        only (Create, Fill, Remove)
        props (Dakloosheidsstatus, sys:SortedRole$Index) verbs (Consult, SetPropertyValue, RemovePropertyValue)
      
      perspective on ActivityKind
        only (Create, Fill, Remove)
        props (Kind, sys:SortedRole$Index) verbs (Consult, SetPropertyValue, RemovePropertyValue)
      
      perspective on MeldCode
        only (Create, Fill, Remove)
        props (Code, sys:SortedRole$Index) verbs (Consult, SetPropertyValue, RemovePropertyValue)
      
      perspective on RelatieSoort
        only (Create, Fill, Remove)
        props (Name, sys:SortedRole$Index) verbs (Consult, SetPropertyValue, RemovePropertyValue)

      perspective on Uitstroom
        only (Create, Fill, Remove)
        props (Name, sys:SortedRole$Index) verbs (Consult, SetPropertyValue, RemovePropertyValue)
      
      screen 
        who
          Administrators
            master
              without props (FirstName)
            detail
          Employees
            master
              without props (FirstName)
            detail
          Ambassadeurs
            master
              fillfrom Employees
              without props (FirstName)
            detail
          HRmedewerker
            master
            detail
          Meekijker
            master
              markdown <### Meekijker
                        Deze rol wordt gevuld door het BrokerServices account van het Transaction-Collection-Point.
                        Dat is een systeem waar Business Information verzameld wordt.
                        De database van dat systeem is de basis van rapportage in de organisatie.
                        >
              -- fillfrom bs:MyBrokers >> TcpContracts
              without props (FirstName)
            detail
        what
          tab "Organisatie"
            row
              markdown <### Stadskamer: de organisatie
                        Hier kun je medewerkers en Kamers beheren. 
                        Maak een Kamer aan onder 'Waar' - Kamers
                        >
            row
              form External
                norolecard
          tab "Referentietabellen"
            row 
              markdown <### Participatieladder
                        De Participatieladder is een referentietabel waarin de verschillende treden van de participatieladder worden beschreven.
                        Je kunt hier treden aanmaken, verwijderen en bewerken. 
                        De voortgang van deelnemers wordt bijgehouden in hun route.
                        >
              table Participatieladder
            row
              markdown <### Reden niet gestart
                        Deze tabel is bedoeld om redenen te verzamelen waarom deelnemers niet zijn gestart met een route.
                        Je kunt hier redenen aanmaken, verwijderen en bewerken. 
                        De reden dat een deelnemer niet is gestart wordt vastgelegd in de route.
                        >
              table RedenNietGestart
            row
              markdown <### Woonsituatie
                        Deze tabel is bedoeld om de woonsituatie van deelnemers bij te houden. 
                        Je kunt hier woonsituaties aanmaken, verwijderen en bewerken. 
                        De woonsituatie van een deelnemer wordt vastgelegd in de route.
                        >
              table Woonsituatie
            row
              markdown <### Soort activiteit
                        Deze tabel is bedoeld om de verschillende soorten activiteiten bij te houden. 
                        Je kunt hier soorten activiteiten aanmaken, verwijderen en bewerken. 
                        Dit gegeven wordt alleen gebruikt voor de verantwoording naar subsidiegevers.
                        >
              table ActivityKind
            row
              markdown <### Meldcode
                        Deze tabel is bedoeld om de verschillende meldcodes bij te houden. 
                        Je kunt hier meldcodes aanmaken, verwijderen en bewerken. 
                        >
              table MeldCode
            row
              markdown <### Relatie noodtelefoon
                        Deze tabel geeft de verschillende soorten relaties wier telefoonnummer als noodtelefoon is opgegeven.
                        >
              table RelatieSoort

            row
              markdown <### Uitstroom
                        Deze tabel geeft de verschillende manieren waarop iemand uit kan stromen.
                        >
              table Uitstroom
        where
          Kamers
            master
            detail

    -- Note that for now we do not require Employees to be PerspectivesUsers. This must change when we roll out the app.
    user Employees (relational) filledBy sys:SocialEnvironment$Persons
      perspective on Employees
        props (FirstName, LastName) verbs (Consult)
      perspective on Kamers
        props (Name) verbs (Consult)
      perspective on External
        props (Name) verbs (Consult)
      
      perspective on MyCaseLoad
        props (Name) verbs (Consult)
      perspective on Participatieladder
        props (Trede, sys:SortedRole$Index) verbs (Consult, SetPropertyValue)
      
      perspective on RedenNietGestart
        props (Reden, sys:SortedRole$Index) verbs (Consult)
      
      perspective on Woonsituatie
        props (Dakloosheidsstatus, sys:SortedRole$Index) verbs (Consult)
      
      perspective on ActivityKind
        props (Kind, sys:SortedRole$Index) verbs (Consult)
      
      perspective on MeldCode
        props (Code, sys:SortedRole$Index) verbs (Consult)
      
      perspective on RelatieSoort
        props (Name, sys:SortedRole$Index) verbs (Consult)

      perspective on Uitstroom
        props (Name, sys:SortedRole$Index) verbs (Consult)

      screen 
        who
          Employees
            master
              without props (FirstName)
            detail
        what
          row
            markdown <### Stadskamer: de organisatie
                      Hier zie je je collegas onder Wie.
                      Kijk onder 'Kamers' voor de verschillende vestigingen.
                      >
        where
          Kamers
            master
            detail
          MyCaseLoad
            master
            detail
          
    user Ambassadeurs (relational) filledBy Employees
      perspective on Employees
        props (FirstName, LastName) verbs (Consult)
      perspective on Routes
        only (CreateAndFill, RemoveContext, Remove)
        props (Name,Compleet) verbs (Consult)
      perspective on Routes >> binding >> context >> Ambassadeur
        only (Create, Fill, Remove)
      perspective on Ambassadeurs
        props (FirstName, LastName) verbs (Consult)
      perspective on Kamers
        props (Name, Street, HouseNumber, PostalCode, City, Phone) verbs (Consult)

      action CreateRoute
        letA
          route <- create context Route bound to Routes
        in
          bind currentactor to Ambassadeur in route >> binding >> context
      
      perspective on MyRoutes
        props (Name) verbs (Consult)
      
      screen
        who
          Ambassadeurs
            master
              without props (FirstName)
            detail
          Employees
            master
              without props (FirstName)
            detail
        what
          row
            markdown <### Stadskamer: routes
                      Hier kun je routes beheren. 
                      Maak een route aan met de knop [[action: CreateRoute|Nieuwe route]] (is ook een actie in het menu linksboven).
                      >
        where
          Routes
            master
              only (RemoveContext)
            detail
          Kamers
            master
              with props (Name)
            detail
              without props (Name)

    user HRmedewerker filledBy (sys:SocialEnvironment$Persons + sys:TheWorld$PerspectivesUsers)
      perspective on Employees
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      screen
        who
          Employees
            master
              fillfrom sys:MySocialEnvironment >> Persons
              props (LastName)
            detail
              props (LastName,FirstName)
        what
        where


    user Meekijker filledBy (bs:BrokerContract$AccountHolder + sys:TheWorld$Onlookers)
    
    context Kamers (relational) filledBy (Kamer)

    context Routes (relational) filledBy Route

    context MyRoutes = filter Routes >> binding with (context >> Ambassadeur filledBy me)

    context MyCaseLoad = filter Routes >> binding with (context >> Begeleider filledBy me)

    thing Participatieladder (relational)
      aspect sys:SortedRole
      property Trede (String)
        readableName
    
    thing RedenNietGestart (relational)
      aspect sys:SortedRole
      property Reden (String)
        readableName
    
    thing Woonsituatie (relational)
      aspect sys:SortedRole
      property Dakloosheidsstatus (String)
        readableName
    thing ActivityKind (relational)
      aspect sys:SortedRole
      property Kind (String)
        readableName
    
    thing MeldCode (relational)
      aspect sys:SortedRole
      property Code (String)
        readableName
    
    thing RelatieSoort (relational)
      aspect sys:SortedRole
      aspect sys:RoleWithName
    
    thing Uitstroom (relational)
      aspect sys:SortedRole
      aspect sys:RoleWithName

  ----------------------------------
  case Kamer
    external
      aspect sys:Addressable
      aspect sys:RoleWithName
    user Initializer = extern >> binder Kamers >> context >> Administrators
      perspective on Groepswerker
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      screen 
        who
          Groepswerker
            master
              fillfrom extern >> binder Kamers >> context >> Employees
              without props (FirstName)
            detail
        what
          row
            markdown <### Deze kamer heeft nog geen Groepswerker\n
                      Hier kun je de Groepswerker benoemen.\n
                      De Groepswerker organiseert de activiteiten.\n
                      * maak een lege rol aan onder 'Wie' - Groepswerker\n
                      * vul met een Medewerker-rol op het clipboard of selecteer uit de lijst.
                      >
                    when not exists Groepswerker >> binding
            markdown <### Deze kamer heeft al een Groepswerker
                      Je hebt eerder een Groepswerker benoemd.
                      >
                    when exists Groepswerker >> binding
        where
    
    user Groepswerker (relational) filledBy Employees 
      perspective on Activities
        only (CreateAndFill, Remove)
        props (Name) verbs (Consult, SetPropertyValue)
      perspective on Groepswerker
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      perspective on ActivityDeelnemers
        props (FirstName, LastName) verbs (Consult)
      perspective on extern
        props (Name, Street, HouseNumber, PostalCode, City, Phone) verbs (Consult, SetPropertyValue)
      perspective on RecenteMeldingen
        props (Datum,MeldCode,DeelnemerNaam) verbs (Consult)
      perspective on ActivityCases
        props (Name) verbs (Consult)
      screen
        who
          Groepswerker
            master
              without props (FirstName)
            detail
          ActivityDeelnemers
            master
              without props (FirstName)
            detail
        what
          row
            markdown <### Kamer: activiteiten\n
                      Hier kun je activiteiten beheren.\n
                      Een Kamer kan meerdere activiteiten hebben.\n
                      Zo maak je een Activiteit aan:\n
                      * maak een Activiteit aan onder 'Wat' - Activiteiten\n
                      * open de activiteit die je hebt aangemaakt\n
                      Alle Regisseurs van deze Kamer zijn automatisch Organisator van de activiteit.
                      >
          row
            form External
              norolecard
              noidentifier
          row
            table RecenteMeldingen
        where
          Activities
            master
            detail
          ActivityCases
            master
            detail

    
    -- TODO: make this a role with a public perspective
    user Bezoeker = me
      perspective on Activities
        props (Name) verbs (Consult)
      perspective on extern
        props (Name, Street, HouseNumber, PostalCode, City, Phone) verbs (Consult)
      screen 
        who
        what
          row
            markdown <### Kamer: activiteiten
                      Hier zie je wat je in deze kamer kunt doen (kijk onder *Waar*, hoofdje *Activiteiten*).
                      >
          row
            form External
              norolecard
              noidentifier
        where
          Activities
            master
            detail
    context Activities (relational) filledBy (Activity, EenmaligeActiviteit)

    -- context ActivityCases = Groepswerker >> binding >> binder Begeleider >> context >> extern 
    context ActivityCases = extern >> binder LocationsOfThisRoute >> context >> extern

    context RecenteMeldingen = filter ActivityCases >> context >> Meldingen >> binding with Datum + 28 days > callExternal sensor:ReadSensor( "clock", "today" ) returns Date
    
    user PotentialDeelnemers = ActivityCases >> context >> Deelnemer
    user ActivityDeelnemers = filter PotentialDeelnemers with ((not exists OntzeggingTot) or (OntzeggingTot < callExternal sensor:ReadSensor( "clock", "today" ) returns Date))
    user DeelnemersMetOntzegging = filter PotentialDeelnemers with ((exists OntzeggingTot) and (OntzeggingTot >= callExternal sensor:ReadSensor( "clock", "today" ) returns Date))

    
    context Stadskamer = extern >> binder Kamers >> context >> extern

  ----------------------------------
  case Activity
    external
      aspect sys:RoleWithName
      property Description (String)
      property Kind (String)
      property Weekday (String)
        enumeration = ("Maandag", "Dinsdag", "Woensdag", "Donderdag", "Vrijdag", "Zaterdag", "Zondag")
      property Dagdeel 
        enumeration = ("Morgen", "Middag", "Avond")
      -- Obsolete, but keep because of historical data
      property StartTime (Time)
      -- Obsolete, but keep because of historical data
      property EndTime (Time)
    
    user ActiviteitDeelnemer (relational) filledBy Deelnemer
      perspective on External
        props (Name, Description, Weekday, Dagdeel) verbs (Consult)
      perspective on Organizer
        props (FirstName, LastName) verbs (Consult)
      perspective on ActiviteitDeelnemer
        props (FirstName, LastName) verbs (Consult)
      screen 
        who
          Organizer
            master
              without props (FirstName)
            detail
          ActiviteitDeelnemer
            master
              without props (FirstName)
            detail
        what
          row
            markdown <### Activiteit: deelname
                      Je bent deelnemer aan deze activiteit.
                      >
          row
            form External
              norolecard
              noidentifier
              fields 
                Description
                  minLines = 3
        where

    user Organizer (default) = extern >> binder Activities >> context >> Groepswerker
      perspective on External
        props (Name, Description, Weekday, Dagdeel, Kind) verbs (Consult, SetPropertyValue)
      perspective on Organizer
        props (FirstName, LastName) verbs (Consult)
      perspective on ActiviteitDeelnemer
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      perspective on Bijeenkomsten
        only (CreateAndFill, RemoveContext)
        props (Datum) verbs (Consult, SetPropertyValue)
        props (Titel) verbs (Consult)
      perspective on Bijeenkomsten >> binding >> context >> Aanwezigen
        only (Create, Fill)
      perspective on DeelnemersMetOntzegging
        props (FirstName, LastName, OntzeggingTot) verbs (Consult)
      action MaakBijeenkomst
        create context Bijeenkomst bound to Bijeenkomsten
      screen 
        who
          Organizer
            master
              without props (FirstName)
            detail
          ActiviteitDeelnemer
            master
              fillfrom extern >> binder Activities >> context >> ActivityDeelnemers
              without props (FirstName)
            detail
          DeelnemersMetOntzegging
            master
              with props (LastName)
            detail
        what
          row
            markdown <### Activiteit
                      Jij bent verantwoordelijk voor deze activiteit.
                      Beschrijf je activiteit
                      >
          row 
            form External
              norolecard
              noidentifier
              with props (Name, Description, Weekday, Dagdeel, Kind)
              fillproperty Kind from (Stadskamer >> context >> ActivityKind sorted by sys:SortedRole$Index) >> Kind
        where
          Bijeenkomsten
            master
              markdown <### Activiteit: bijeenkomsten
                          Hier kun je bijeenkomsten aanmaken om aanwezigheid te registreren [[action:MaakBijeenkomst|Maak bijeenkomst]]. 
                          Een activiteit kan meerdere bijeenkomsten hebben.
                          Vul de datum van de bijeenkomst in!
                          >
              with props (Titel)
            detail
    user DeelnemersMetOntzegging = extern >> binder Activities >> context >> DeelnemersMetOntzegging
    -- Dit moet een rol met een publiek perspectief worden.
    user Bezoeker = me
      perspective on External
        props (Name, Description, Weekday, Dagdeel) verbs (Consult)
      perspective on Organizer
        props (FirstName, LastName) verbs (Consult)
      screen 
        who
        what
          row
            markdown <### Activiteit
                      Hier zie je wat je kunt doen in deze activiteit.
                      >
          row 
            form External            
              norolecard
              noidentifier
        where
    context Bijeenkomsten (relational) filledBy Bijeenkomst
      on entry
        do for Organizer
          bind context >> ActiviteitDeelnemer to Aanwezigen in binding >> context
    context Stadskamer = extern >> binder Activities >> context >> Stadskamer
  
  ----------------------------------
  case EenmaligeActiviteit
    external
      aspect sys:RoleWithName
      property Description (String)
      property Kind (String)
      property StartTime (DateTime)
      property EndTime (DateTime)
    
    user ActiviteitDeelnemer (relational) filledBy Deelnemer
      perspective on External
        props (Name, Description, StartTime, EndTime) verbs (Consult)
      perspective on Organizer
        props (FirstName, LastName) verbs (Consult)
      perspective on ActiviteitDeelnemer
        props (FirstName, LastName) verbs (Consult)
      screen 
        who
          Organizer
            master
              without props (FirstName)
            detail
          ActiviteitDeelnemer
            master
              without props (FirstName)
            detail
        what
          row
            markdown <### Eenmalige activiteit
                      Je bent ingeschreven voor deze eenmalige activiteit.
                      >
          row
            form External
              norolecard
              noidentifier
              fields 
                Description
                  minLines = 3
        where

    user Organizer (default) = extern >> binder Activities >> context >> Groepswerker
      perspective on External
        props (Name, Description, StartTime, EndTime, Kind) verbs (Consult, SetPropertyValue)
      perspective on Organizer
        props (FirstName, LastName) verbs (Consult)
      perspective on ActiviteitDeelnemer
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      perspective on DeelnemersMetOntzegging
        props (FirstName, LastName, OntzeggingTot) verbs (Consult)
      screen 
        who
          Organizer
            master
              without props (FirstName)
            detail
          ActiviteitDeelnemer
            master
              fillfrom extern >> binder Activities >> context >> ActivityDeelnemers
              without props (FirstName)
            detail
          DeelnemersMetOntzegging
            master
              with props (LastName)
            detail
        what
          row
            markdown <### Activiteit
                      Jij bent verantwoordelijk voor deze activiteit.
                      Beschrijf je activiteit
                      >
          row 
            form External
              norolecard
              noidentifier
              with props (Name, Description, StartTime, EndTime, Kind)
              fillproperty Kind from (Stadskamer >> context >> ActivityKind sorted by sys:SortedRole$Index) >> Kind
              fields 
                Description
                  minLines = 3
        where
    user DeelnemersMetOntzegging = extern >> binder Activities >> context >> DeelnemersMetOntzegging
    -- Dit moet een rol met een publiek perspectief worden.
    user Bezoeker = me
      perspective on External
        props (Name, Description, StartTime, EndTime) verbs (Consult)
      perspective on Organizer
        props (FirstName, LastName) verbs (Consult)
      screen 
        who
        what
          row
            markdown <### Eenmalige activiteit
                      Deze activiteit valt op een bepaalde datum en is eenmalig
                      >
          row 
            form External            
              norolecard
              noidentifier
              fields 
                Description
                  minLines = 3
        where
    context Stadskamer = extern >> binder Activities >> context >> Stadskamer
  
  ----------------------------------
  case Bijeenkomst
    state Open = extern >> ((not exists Gerapporteerd) or (Gerapporteerd == true))
    on exit 
      do for Organizer
        delete role Aanwezigen
    external
      property Datum (Date)
      property Titel = "Bijeenkomst " + callExternal utl:FormatDateTime( Datum, "nl-NL", "{\"dateStyle\":\"long\"}" ) returns String
        readableName
      property Gerapporteerd (Boolean)
    user Organizer = extern >> binder Bijeenkomsten >> context >> Organizer
      perspective on Aanwezigen
        only (Delete) 
        props (FirstName, LastName) verbs (Consult)
        props (Aanwezig) verbs (Consult)
      perspective on extern
        props (Datum, Gerapporteerd) verbs (Consult, SetPropertyValue)
      in context state Open
        perspective on Aanwezigen
          only (Create, Fill, Remove)
          props (FirstName, LastName) verbs (Consult)
          props (Aanwezig) verbs (Consult, SetPropertyValue)
        perspective on extern
          props (Datum, Gerapporteerd) verbs (Consult, SetPropertyValue)
        perspective on EenmaligeDeelnemers
          only (Create, Fill, Remove)
          props (FirstName,LastName) verbs (Consult)
        perspective on Passanten
          only (Create, Remove)
          props (FirstName,LastName) verbs (SetPropertyValue, Consult)
      screen 
        who
        what
          row
            markdown <### Bijeenkomst: datum en rapportage
                      Vul de datum van de bijeenkomst in. 
                      Na de bijeenkomst kun je hier ook aangeven of de bijeenkomst is gerapporteerd.
                      Daarmee sluit je hem af en kun je niets meer aanpassen.
                      >
          row
            form External
                norolecard
                noidentifier
          row
            markdown <### Bijeenkomst: deelnemers
                      * Vink deelnemers aan die aanwezig zijn.
                      * Je kunt zo nodig deelnemers toevoegen.
                      * Je mag afwezige deelnemers verwijderen, maar dat is niet nodig.
                      >
          row
            table Aanwezigen
              fillfrom extern >> binder Bijeenkomsten >> context >> ActiviteitDeelnemer
              with props (FirstName, LastName, Aanwezig)
          row
            markdown <### Eenmalige deelnemers uit deze kamer
                      Je kunt uit de lijst deelnemers van de Kamer iemand toevoegen die een keer mee wil doen.
                      Gebeurt dat vaker, voeg hem of haar dan toe aan de deelnemers van deze activiteit.
                      >
            table EenmaligeDeelnemers
              fillfrom extern >> binder Bijeenkomsten >> context >> ((extern >> binder Activities >> context >> ActivityDeelnemers) difference ActiviteitDeelnemer >> binding)
              with props (FirstName, LastName)
          row
            markdown <### Bezoekers uit andere kamers
                      Hier kies uit de hele lijst bekende deelnemers van alle kamers.
                      LET OP: deze functionaliteit is nog niet gemaakt!
                      >
          row 
            markdown <### Passanten
                      Een passant is iemand die niet bij Stadskamer bekend is. Vul Voor- en Achternaam in.
                      >
            table Passanten

        where
    user Aanwezigen (relational) filledBy Deelnemer
      property Aanwezig (Boolean)
    
    user EenmaligeDeelnemers (relational) filledBy Deelnemer

    user Passanten (relational)
      aspect sys:Identifiable

    user Geregistreerden = (filter Aanwezigen with Aanwezig) union EenmaligeDeelnemers union Passanten

    user Meekijker = Organizer >> binding >> context >> Meekijker
      -- Perspective on Organizer misses. However, the Meekijker doesn't need it: it just collects registrations.
      perspective on Geregistreerden
        props (FirstName, LastName) verbs (Consult)
      perspective on EenmaligeDeelnemers
        props (FirstName,LastName) verbs (Consult)
      perspective on extern
        props (Datum) verbs (Consult)
      
  ----------------------------------
  case Route
    aspect sys:ContextWithNotification
    external
      property Name = context >> Deelnemer >> LastName
        readableName
      property KiesUitAdresboek (Boolean)
      property Compleet = context >> Deelnemer >> StamgegevensCompleet
    
    on entry
      do for Ambassadeur
        letA
          nuser <- create role NonPerspectivesUsers in sys:TheWorld
          deelnemer <- create role Deelnemer
        in
          bind nuser to Persons in sys:MySocialEnvironment
          bind_ nuser >> binder sys:SocialEnvironment$Persons >>= first to deelnemer
          bind nuser to CreatedUser
          create role Financiering
          create role RisicoInventarisatie
          DatumWelkomstGesprek = (callExternal sensor:ReadSensor( "clock", "today" ) returns Date) for deelnemer
    
    state BewerkDeelnemer = not extern >> KiesUitAdresboek
      perspective of Ambassadeur
        perspective on Deelnemer
          props (FirstName,LastName) verbs (Consult, SetPropertyValue)
    
    state VerwijderDeelnemer = extern >> KiesUitAdresboek
      on entry
        do for Ambassadeur
          -- The Persons instance.
          remove role CreatedUser >> binding >> binder sys:SocialEnvironment$Persons
          -- The NonPerspectivesUsers instance.
          remove role CreatedUser >> binding
          -- The CreatedUser instance
          remove role CreatedUser
    
    user CreatedUser filledBy sys:TheWorld$NonPerspectivesUsers
    ----------------------------------
    -- Note that for now we do not require Deelnemer to be PerspectivesUsers. This must change when Deelnemers can use the app.
    user Deelnemer filledBy sys:SocialEnvironment$Persons
      state OntzeggingVerloopt = sys:MySystem >> extern >> CurrentDate >= OntzeggingTot - 7 days
        on entry
          notify Begeleider
            "De einddatum van de actieve ontzegging is over (minder dan) een week, op { callExternal util:FormatDateTime( OntzeggingTot, "nl-NL", "{\"dateStyle\": \"short\"}" ) returns String}"
      property WelkomstGesprek (String)
      property Vraag (String)
      property Verheldering (String)

      property Geboortedatum (Date)
      property NoodTelefoon (String)
      property RelatieNoodTelefoon (String)
      property Bijzonderheden (String)
      property NietGestartReden (String)
      property Dakloos (String)
      property DatumWelkomstGesprek (Date)
      property OntzeggingTot = (filter context >> Meldingen with (SoortRapportage == "Ontzegging")) >> TotDatum >>= maximum
      property ToegangOntzegd (Boolean)
      property StamgegevensCompleet = (exists Geboortedatum) and 
        (exists NoodTelefoon) and 
        (exists RelatieNoodTelefoon) and
        (exists FirstName) and
        (exists LastName) and
        (exists Street) and
        (exists HouseNumber) and
        (exists PostalCode) and
        (exists City)
      

      perspective on Deelnemer
        props (FirstName, LastName, WelkomstGesprek, DatumWelkomstGesprek, Vraag, Verheldering, ToegangOntzegd) verbs (Consult)
        props (NoodTelefoon,RelatieNoodTelefoon) verbs (Consult, SetPropertyValue, DeleteProperty)
      perspective on RisicoInventarisatie
        only (Create, Fill)
        props (Medicatie, SignaleringsPlan, Agressie, Vallen, Diabetes, Epilepsie, Zicht, Gehoor) verbs (Consult, SetPropertyValue)
        props (Name) verbs (Consult)
      perspective on Begeleider
        props (FirstName, LastName) verbs (Consult)
      perspective on Ambassadeur
        props (FirstName, LastName) verbs (Consult)
      perspective on MyActivities
        props (Name) verbs (Consult)
      perspective on MyActivities >> context >> Organizer
        props (FirstName,LastName) verbs (Consult)
      perspective on BezochteBijeenkomsten
        props (Datum,Titel) verbs (Consult)

      screen
        who
          Ambassadeur
            master
              without props (FirstName)
            detail
          Begeleider
            master
              without props (FirstName)
            detail
          Deelnemer
            master
              without props (FirstName, Street, HouseNumber, PostalCode, City, Phone, Geboortedatum, NoodTelefoon, Vraag, Verheldering, Bijzonderheden)
            detail
              without props (Vraag, Verheldering, NoodTelefoon)
        what
          tab "Route"
            row
            markdown <### Dit is je route
                      Hier zie je de vraag die je hebt gesteld bij het intakegesprek.
                      >
            row
              form Deelnemer
                norolecard
                without props (FirstName, LastName, Street, HouseNumber, PostalCode, City, Phone, Geboortedatum, NoodTelefoon)
          tab "Risico-inventarisatie"
            form RisicoInventarisatie
              norolecard
              noidentifier
          tab "Bezochte bijeenkomsten"
            row
              table BezochteBijeenkomsten
        where
          MyActivities
            master
            detail


    ----------------------------------
    user Begeleider filledBy Stadskamer$Employees
      aspect sys:ContextWithNotification$NotifiedUser
      state VoortgangAchterstallig = (exists binding) and
        (sys:MySystem >> extern >> CurrentDate > ((context >> Voortgang >> Datum >>= maximum) + 26 weeks))
        on entry
          notify Begeleider
            "De laatste voortgangsrapportage is meer dan 26 weken geleden. Maak een nieuwe voortgangsrapportage."
      perspective on Begeleider
        props (FirstName, LastName) verbs (Consult)
      perspective on Deelnemer
        props (FirstName, LastName,OntzeggingTot,StamgegevensCompleet) verbs (Consult)
        props (Vraag, Verheldering, Street, HouseNumber, PostalCode, City, Phone, Geboortedatum, NoodTelefoon, RelatieNoodTelefoon, Bijzonderheden,Dakloos,DatumWelkomstGesprek,NietGestartReden,WelkomstGesprek,ToegangOntzegd) verbs (Consult, SetPropertyValue, DeleteProperty)
      perspective on Ambassadeur
        props (FirstName, LastName) verbs (Consult)
      perspective on RisicoInventarisatie
        only (Create, Fill)
        props (Medicatie, SignaleringsPlan, Agressie, Vallen, Diabetes, Epilepsie, Zicht, Gehoor) verbs (Consult, SetPropertyValue)
        props (Name) verbs (Consult)
      perspective on Persoonsbeeld
        only (Create, Fill)
        props (Diagnose, Levensgeschiedenis, Lichamelijk, Cognitief, SociaalEmotioneel) verbs (Consult, SetPropertyValue)
        props (Name) verbs (Consult)
      perspective on Financiering
        props (BSN, Gemeente, WMOOverigeGemeenten, PGB, WLZ, Overig) verbs (Consult)
      perspective on MyActivities
        props (Name) verbs (Consult)
      perspective on MyActivities >> context >> Organizer
        props (FirstName,LastName) verbs (Consult)
      perspective on Doorverwijzer
        only (Create, Fill, Remove)
        props (Organisatie, Phone, EmailAddress) verbs (Consult, SetPropertyValue)
        props (FirstName, LastName) verbs (Consult)
      perspective on Voortgang
        only (CreateAndFill, RemoveContext)
        props (Datum, Fase, Verslag) verbs (Consult, SetPropertyValue)
      perspective on Meldingen
        only (CreateAndFill, RemoveContext)
        props (Datum, SoortRapportage,Inhoud)
      perspective on LocationsOfThisRoute
        only (Create, Fill, Remove)
        props (Name, Street, HouseNumber, PostalCode, City) verbs (Consult)
      perspective on BezochteBijeenkomsten
        props (Datum,Titel) verbs (Consult)

      screen
        who
          Ambassadeur
            master
              with props (LastName)
            detail
          Begeleider
            master
              with props (LastName)
            detail
          Deelnemer
            master
              with props (LastName)
            detail
              with props (FirstName,LastName,OntzeggingTot)
          Doorverwijzer
            master
              with props (LastName)
            detail
        what
          tab "Basisgegevens"
            row
              markdown <### Een deelnemer die je begeleidt
                        Hier zie je de vraag die de deelnemer heeft gesteld bij het intakegesprek.
                        >
            when not Deelnemer >> StamgegevensCompleet
              row 
                markdown <**De stamgegevens zijn nog niet volledig ingevuld!**>
            row
              form Deelnemer
                norolecard
                noidentifier
                with props (FirstName,LastName,DatumWelkomstGesprek,Street,HouseNumber,PostalCode,City,Phone,Geboortedatum,NoodTelefoon,RelatieNoodTelefoon,Dakloos)
                fillproperty Dakloos from (Stadskamer >> context >> Woonsituatie sorted by sys:SortedRole$Index) >> Dakloosheidsstatus
                fillproperty RelatieNoodTelefoon from (Stadskamer >> context >> RelatieSoort sorted by sys:SortedRole$Index) >> Name 
          tab "Route"
            form Deelnemer
              norolecard
              with props (LastName,DatumWelkomstGesprek,WelkomstGesprek,Vraag,Verheldering,Bijzonderheden,NietGestartReden)
              fillproperty NietGestartReden from (Stadskamer >> context >> RedenNietGestart sorted by sys:SortedRole$Index) >> Reden
              fields
                WelkomstGesprek
                  minLines = 3
                Vraag
                  minLines = 3
                Verheldering
                  minLines = 3
                Bijzonderheden
                  minLines = 3
            row
              when not exists Deelnemer >> NietGestartReden
                markdown <### Voortgang
                          Hier kun je de voortgang van de deelnemer bijhouden. Kies een fase uit de Participatieladder en voeg eventueel een opmerking toe.
                          >
              when not exists Deelnemer >> NietGestartReden              
                table Voortgang
                  fillproperty Fase from (Stadskamer >> context >> Participatieladder sorted by sys:SortedRole$Index) >> Trede
                  fields
                    Verslag
                      minLines = 4
                      columnWeight = 3
          tab "Risico-inventarisatie"
            form RisicoInventarisatie
              norolecard
              noidentifier
          tab "Financiering"
            form Financiering
              norolecard
              without props (BSN)
            when Financiering >> (PGB or WLZ or exists Overig)  
              row
                form Financiering
                  noidentifier
                  norolecard
                  with props (BSN)                  
            when Financiering >> WLZ
              row
                markdown <### Route: WLZ-indicatie
                          Deze deelnemer heeft een WLZ-indicatie. 
                          Voer de onderstaande risico-inventarisatie zo volledig mogelijk in.
                          >
              row
                form RisicoInventarisatie
                  norolecard
              row
                form Persoonsbeeld
                  norolecard
                  noidentifier
                  fields 
                    Diagnose
                      minLines = 3
          tab "Meldingen"
            when Deelnemer >> (not ToegangOntzegd and ((exists OntzeggingTot) and OntzeggingTot >= callExternal sensor:ReadSensor( "clock", "today" ) returns Date))
              row 
                markdown <### Beslis of deze deelnemer de toegang ontzegd wordt
                          Er is een melding met ontzegging en een einddatum die nog niet is verstreken.
                          >
                form Deelnemer
                  norolecard
                  noidentifier
                  with props (ToegangOntzegd, OntzeggingTot)
            when Deelnemer >> ToegangOntzegd
              row 
                markdown <### Deze deelnemer is de toegang ontzegd
                          >
                form Deelnemer
                  norolecard
                  noidentifier
                  with props (ToegangOntzegd, OntzeggingTot)
                
            row
              markdown <### Meldingen
                        Hier kun je meldingen maken voor collega's.
                        >
              table Meldingen
                with props (Datum,SoortRapportage,Inhoud)
                fields
                  Inhoud
                    minLines = 4
                    columnWeight = 3
          tab "Bezochte bijeenkomsten"
            row
              table BezochteBijeenkomsten
        where
          MyActivities
            master
            detail
          LocationsOfThisRoute
            master
              fillfrom Begeleider >> binding >> context >> Kamers >> binding
              without props (Street, HouseNumber, PostalCode, City)
            detail
          Voortgang
            master
              with props (Datum)
            detail
              with props (Verslag)

    ----------------------------------
    user Ambassadeur filledBy Stadskamer$Employees
      perspective on External
        props (KiesUitAdresboek) verbs (Consult, SetPropertyValue)
      perspective on sys:TheWorld >> NonPerspectivesUsers
        only (Create, Remove)
      perspective on sys:MySocialEnvironment >> Persons
        only (Create, Fill, Remove)
      perspective on CreatedUser
        only (Create, Fill, Remove)
      perspective on Begeleider
        only (Create, Fill, Remove)
        props (FirstName, LastName) verbs (Consult)
      perspective on Deelnemer
        only (Create, Fill, Remove)
        props (WelkomstGesprek, DatumWelkomstGesprek, Vraag, Verheldering, Street, HouseNumber, PostalCode, City, Phone, Geboortedatum, NoodTelefoon, RelatieNoodTelefoon, Bijzonderheden, NietGestartReden, Dakloos) verbs (Consult, SetPropertyValue, DeleteProperty)
        props (FirstName, LastName) verbs (Consult)
      perspective on Ambassadeur
        props (FirstName, LastName) verbs (Consult)
      perspective on Financiering
        only (Create, Fill)
        props (BSN, Gemeente, WMOOverigeGemeenten, PGB, WLZ, Overig) verbs (Consult, SetPropertyValue)
      perspective on RisicoInventarisatie
        only (Create, Fill)
        props (Medicatie, SignaleringsPlan, Agressie, Vallen, Diabetes, Epilepsie, Zicht, Gehoor) verbs (Consult, SetPropertyValue)
        props (Name) verbs (Consult)
      perspective on Persoonsbeeld
        only (Create, Fill)
        props (Diagnose, Levensgeschiedenis, Lichamelijk, Cognitief, SociaalEmotioneel, Houdingswaarden, Omgevingsvoorwaarden, Overige) verbs (Consult, SetPropertyValue)
        props (Name) verbs (Consult)
      perspective on LocationsOfThisRoute
        only (Create, Fill, Remove)
        props (Name, Street, HouseNumber, PostalCode, City) verbs (Consult)
      perspective on Doorverwijzer
        only (Create, Fill, Remove)
        props (Organisatie, Phone, EmailAddress) verbs (Consult, SetPropertyValue)
        props (FirstName, LastName) verbs (Consult)
      screen
        who
          Ambassadeur
            master
              without props (FirstName)
            detail
          Begeleider
            master
              fillfrom selectFrom LocationsOfThisRoute >> binding >> context just Kamer >> Groepswerker >> binding 
              without props (FirstName)
            detail
          Deelnemer
            master
              fillfrom sys:MySocialEnvironment >> Persons
              with props (LastName)
            detail
              with props (FirstName, LastName, Phone)
          Doorverwijzer
            master
              with props (LastName)
            detail          
        what
          tab "Basisgegevens"
            row 
              markdown <### Route van deelnemer
                        * Vul deelnemer gegevens in.
                        >
            when not Deelnemer >> StamgegevensCompleet
              row 
                markdown <**De stamgegevens zijn nog niet volledig ingevuld!**>
            when not extern >> KiesUitAdresboek
              row
                markdown <* Wil je iemand uit je adresboek kiezen, klik dan het vinkje aan.
                            LET OP: heb je al een voor- en achternaam ingevuld, dan verdwijnen die!
                          >
                form External
                  norolecard
                  noidentifier
            row
              form Deelnemer
                norolecard
                with props (FirstName,LastName,DatumWelkomstGesprek,Street,HouseNumber,PostalCode,City,Phone,Geboortedatum,Dakloos)
                fillproperty Dakloos from (Stadskamer >> context >> Woonsituatie sorted by sys:SortedRole$Index) >> Dakloosheidsstatus
            row
              markdown <### Noodtelefoon
                        Kies in welke relatie de deelnemer staat tot de eigenaar van het noodtelefoonnummer>
              form Deelnemer
                norolecard
                noidentifier
                with props (NoodTelefoon,RelatieNoodTelefoon)
                fillproperty RelatieNoodTelefoon from (Stadskamer >> context >> RelatieSoort sorted by sys:SortedRole$Index) >> Name 
          tab "Route"
            row 
              form Deelnemer
                norolecard
                with props (LastName,DatumWelkomstGesprek,WelkomstGesprek,Vraag,Bijzonderheden,NietGestartReden)
                fields
                  WelkomstGesprek
                    minLines = 3
                  Vraag
                    minLines = 3
                  Verheldering
                    minLines = 3
                  Bijzonderheden
                    minLines = 3
          tab "Financiering"
            form Financiering
              norolecard
              without props (BSN)
            when Financiering >> (PGB or WLZ or exists Overig)  
              row
                form Financiering
                  noidentifier
                  norolecard
                  with props (BSN)                  
            when Financiering >> WLZ
              row
                markdown <### Route: WLZ-indicatie
                          Deze deelnemer heeft een WLZ-indicatie. 
                          Voer de onderstaande risico-inventarisatie zo volledig mogelijk in.
                          >
              row
                form RisicoInventarisatie
                  norolecard
              row
                form Persoonsbeeld
                  norolecard
                  noidentifier
                  fields 
                    Diagnose
                      minLines = 3
        where
          LocationsOfThisRoute
            master
              -- fillfrom Begeleider >> binding >> binder EmployeeOnLocation >> context >> extern orElse Begeleider >> binding >> binder Coworkers >> context >> extern
              fillfrom Ambassadeur >> binding >> context >> Kamers >> binding
              without props (Street, HouseNumber, PostalCode, City)
            detail
    ----------------------------------
    user KamerMedewerker = LocationsOfThisRoute >> binding >> context >> Groepswerker
      perspective on Begeleider
        props (FirstName, LastName) verbs (Consult)
      perspective on Deelnemer
        props (FirstName, LastName,OntzeggingTot,StamgegevensCompleet) verbs (Consult)
        props (Vraag, Verheldering, Street, HouseNumber, PostalCode, City, Phone, Geboortedatum, NoodTelefoon, RelatieNoodTelefoon, Bijzonderheden,Dakloos,DatumWelkomstGesprek,NietGestartReden,WelkomstGesprek,ToegangOntzegd) verbs (Consult)
      perspective on MyActivities
        props (Name) verbs (Consult)
      perspective on MyActivities >> context >> Organizer
        only ()
        props (FirstName) verbs (Consult)
      perspective on Meldingen
        only (CreateAndFill, RemoveContext)
        props (Datum, SoortRapportage,Inhoud) verbs (Consult)
      perspective on BezochteBijeenkomsten
        props (Datum,Titel) verbs (Consult)

      screen
        who
          Begeleider
            master
              with props (LastName)
            detail
          Deelnemer
            master
              with props (LastName)
            detail
              with props (FirstName,LastName,OntzeggingTot)
        what
          tab "Basisgegevens"
            row
              markdown <### Een deelnemer die je begeleidt
                        Hier zie je de vraag die de deelnemer heeft gesteld bij het intakegesprek.
                        >
            when not Deelnemer >> StamgegevensCompleet
              row 
                markdown <**De stamgegevens zijn nog niet volledig ingevuld!**>
            row
              form Deelnemer
                norolecard
                noidentifier
                with props (FirstName,LastName,DatumWelkomstGesprek,Street,HouseNumber,PostalCode,City,Phone,Geboortedatum,NoodTelefoon,RelatieNoodTelefoon,Dakloos)
                fillproperty Dakloos from (Stadskamer >> context >> Woonsituatie sorted by sys:SortedRole$Index) >> Dakloosheidsstatus
                fillproperty RelatieNoodTelefoon from (Stadskamer >> context >> RelatieSoort sorted by sys:SortedRole$Index) >> Name 
          tab "Route"
            form Deelnemer
              norolecard
              with props (LastName,DatumWelkomstGesprek,WelkomstGesprek,Vraag,Verheldering,Bijzonderheden,NietGestartReden)
              fields
                WelkomstGesprek
                  minLines = 3
                Vraag
                  minLines = 3
                Verheldering
                  minLines = 3
                Bijzonderheden
                  minLines = 3
          tab "Meldingen"
            when Deelnemer >> (not ToegangOntzegd and ((exists OntzeggingTot) and OntzeggingTot >= callExternal sensor:ReadSensor( "clock", "today" ) returns Date))
              row 
                markdown <### Beslis of deze deelnemer de toegang ontzegd wordt
                          Er is een melding met ontzegging en een einddatum die nog niet is verstreken.
                          >
                form Deelnemer
                  norolecard
                  noidentifier
                  with props (ToegangOntzegd, OntzeggingTot)
            when Deelnemer >> ToegangOntzegd
              row 
                markdown <### Deze deelnemer is de toegang ontzegd
                          >
                form Deelnemer
                  norolecard
                  noidentifier
                  with props (ToegangOntzegd, OntzeggingTot)
                
            row
              markdown <### Meldingen
                        Hier kun je meldingen maken voor collega's.
                        >
              table Meldingen
                with props (Datum,SoortRapportage,Inhoud)
                fields
                  Inhoud
                    minLines = 4
                    columnWeight = 3
          tab "Bezochte bijeenkomsten"
            row
              table BezochteBijeenkomsten
        where
    ----------------------------------
    thing Financiering
      property Naam = context >> Deelnemer >> LastName
        readableName
      property BSN (Number)
        minLength = 9
        maxLength = 9
      property Gemeente (String)
        enumeration = ("Doetinchem", "Oost-Gelre", "Berkelland", "Monterland", "Bronckhorst")
      property WMOOverigeGemeenten (Boolean)
      property PGB (Boolean)
      property WLZ (Boolean)
      property Overig (String)
    ----------------------------------
    thing RisicoInventarisatie
      property Name = context >> Deelnemer >> LastName
        readableName
      property Medicatie (String)
      property SignaleringsPlan (String)
      property Agressie (String)
      property Vallen (String)
      property Diabetes (String)
      property Epilepsie (String)
      property Zicht (String)
      property Gehoor (String)

    ----------------------------------
    thing Persoonsbeeld
      property Name = context >> Deelnemer >> LastName
        readableName
      property Diagnose (String)
      property Levensgeschiedenis (String)
      property Lichamelijk (String)
      property Cognitief (String)
      property SociaalEmotioneel (String)
      property Houdingswaarden (String)
      property Omgevingsvoorwaarden (String)
      property Overige (String)
    ----------------------------------
    context MyActivities = Deelnemer >> binder Activity$ActiviteitDeelnemer >> context >> extern
    ----------------------------------
    context LocationsOfThisRoute (relational) filledBy Kamer
    ----------------------------------
    user Doorverwijzer (relational) filledBy sys:SocialEnvironment$Persons
      property Organisatie (String)
    ----------------------------------
    context Voortgang (relational) filledBy VoortgangsRapportage
    ----------------------------------
    context Meldingen (relational) filledBy Melding
    ----------------------------------
    context BezochteBijeenkomsten = Deelnemer >> binder Aanwezigen >> context >> extern
    ----------------------------------
    -- We want a public role with a limited view on the Route.
    -- All users that should be able to contribute to that perspective on the route should have writing rights
    -- on the location where the public resources are stored. For now that should be Ambassadeur and Begeleider.
    -- To begin with, we can make the database public.
    -- Later, we must make it write-protected and use MakeWritingMemberOf to give Ambassadeurs and Begeleiders write access.
    -- This requires SERVERADMIN rights.
    -- Consequently, we then need to have an owned Couchdb instance for a Stadskamer organization.
    ----------------------------------
    context Stadskamer = extern >> binder Routes >> context >> extern
    ----------------------------------

  case VoortgangsRapportage
    external
      on entry
        do for Initializer
          bind binder Voortgang >> context >> Begeleider >>= first to Auteur
          Datum = callExternal sensor:ReadSensor( "clock", "today" ) returns Date
      property Datum (Date)
        readableName
      property Verslag (String)
      property Fase (String)
    
    user Initializer = me
      perspective on Auteur
        only (Create, Fill)
      perspective on External
        props (Datum) verbs (Consult, SetPropertyValue)
    
    user Auteur filledBy Begeleider
      perspective on extern
        props (Datum, Verslag, Fase)
      
      screen
        who
        what
          row
            markdown <### Voortgang
                      Hier kun je de voortgang van de deelnemer bijhouden. Kies een fase uit de Participatieladder en voeg eventueel een opmerking toe.
                      >
            form External
              norolecard
              noidentifier
              with props (Datum, Fase, Verslag)
              fillproperty Fase from (Stadskamer >> context >> Participatieladder sorted by sys:SortedRole$Index) >> Trede
              fields 
                Verslag
                  minLines = 10
        where

    user Lezer = me
      perspective on extern
        props (Datum, Verslag, Fase) verbs (Consult)
      perspective on Auteur
        props (FirstName,LastName) verbs (Consult)

      screen
        who
          Auteur
            master
            detail
        what
          row
            form External
              norolecard
              noidentifier
              with props (Datum, Fase, Verslag)
              fields 
                Verslag
                  minLines = 10
        where

    context Stadskamer = extern >> binder Voortgang >> context >> Stadskamer

  case Melding
    external
      on entry
        do for Initializer
          bind binder Meldingen >> context >> Begeleider >>= first to Auteur
          Datum = callExternal sensor:ReadSensor( "clock", "today" ) returns Date
      property Datum (Date)
        readableName
      property Inhoud (String)
      property SoortRapportage (String)
        enumeration = ("Ongewenst gedrag", "Meldcode", "Huisvesting", "Ontzegging")
      property MeldCode (String)
      property Dakloosheid (String)
      property TotDatum (Date)
      property DeelnemerNaam = binder Meldingen >> context >> Deelnemer >> LastName

    user Initializer = me
      perspective on External
        props (Datum) verbs (SetPropertyValue)
      perspective on Auteur
        only (Create, Fill)
    user Auteur filledBy Begeleider
      perspective on External
        props (Datum, Inhoud, SoortRapportage, MeldCode, Dakloosheid, TotDatum) verbs (Consult, SetPropertyValue)
      
      screen
        who
        what
          row
            markdown <### Melding
                      Hier kun je een melding registreren. Vul de benodigde gegevens in.
                      >
            form External
              norolecard
              noidentifier
              with props (Datum, SoortRapportage)

          row
            when extern >> SoortRapportage == "Meldcode"
              form External
                norolecard
                noidentifier
                with props (MeldCode, Inhoud)
                fillproperty MeldCode from (Stadskamer >> context >> MeldCode sorted by sys:SortedRole$Index) >> Code
                fields 
                  Inhoud
                    minLines = 30

            when extern >> SoortRapportage == "Ongewenst gedrag"
              form External
                with props (Datum, Inhoud)
                fields 
                  Inhoud
                    minLines = 30

            when extern >> SoortRapportage == "Huisvesting"          
              form External
                with props (Datum, Inhoud, Dakloosheid)
                fillproperty Dakloosheid from (Stadskamer >> context >> Woonsituatie sorted by sys:SortedRole$Index) >> Dakloosheidsstatus
                fields 
                  Inhoud
                    minLines = 30
            
            when extern >> SoortRapportage == "Ontzegging"
              form External
                norolecard
                with props (Datum, TotDatum, Inhoud)
                fields 
                  Inhoud
                    minLines = 30
                
        where
    
    context Stadskamer = extern >> binder Meldingen >> context >> Stadskamer
