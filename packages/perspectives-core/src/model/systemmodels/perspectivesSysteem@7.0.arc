-- Copyright Joop Ringelberg and Cor Baars 2019, 2020, 2021, 2022, 2023, 2024, 2026

-- PDRDEPENDENCY
domain model://perspectives.domains#System@7.0
  use sys for model://perspectives.domains#System
  use cdb for model://perspectives.domains#Couchdb
  use ser for model://perspectives.domains#Serialise
  use sensor for model://perspectives.domains#Sensor
  use util for model://perspectives.domains#Utilities

  -- model:System (short for model://perspectives.domains#System) is booted in a unique way.
  -- Other models rely on there being an instance of sys:PerspectivesSystem and an Installer role in it.
  -- That precondition obviously fails for this model.
  -- Consequently, we create both in code. 
  -- We also create their indexed names, so we can refer to them below.
  -- The instance of TheWorld and the instance of PerspectivesUsers that represents the person that creates this installation,
  -- has to be created in the PDR as well. We also add the public key of the end user.
  on entry
    do for sys:PerspectivesSystem$Installer
      letA
        start <- create role StartContexts in sys:MySystem
        adressbook <- create role StartContexts in sys:MySystem
      in
        bind_ sys:MySystem >> extern to start
        Name = "My System" for start
        IsSystemModel = true for start
        bind_ sys:MySocialEnvironment >> extern to adressbook
        Name = "Adressbook" for adressbook
    do for Upgrader
        create role SystemDataUpgrade


        -- NOTE that the following line only compiles correctly when
        --    * the referred Repository and the type describing its model (model://perspectives.domains/CouchdbManagement) are available;
        -- which in turn requires a previously existing installation with both the System and CouchdbManagement model available to compile them.
        -- This is because the line below is a forward reference to a CouchdbManagement type.
        -- This is a Catch22 situation that fully plays out when we recompile all models of an installation. 
        -- For that reason, it is removed from the source that is included in the DomeinFile. Instead, it is added during system setup.

        -- Add the perspectives.domains repository as BaseRepository:
        -- bind publicrole pub:https://perspectives.domains/cw_servers_and_repositories/#perspectives_domains$External to BaseRepository in sys:MySystem

  -- PDRDEPENDENCY
  aspect user sys:PerspectivesSystem$Installer

  -- We compute Upgrader as `me` because `me` is set up in the PDR before any PL state reactions
  -- execute, so it is available from the very first on-entry action in the domain context.
  user Upgrader = me
    perspective on SystemDataUpgrade
      only (Create, Fill)
      props (LastHandledUpgrade) verbs (SetPropertyValue, Consult)

  -- This is used to upgrade the PDR data model when a new version of the PDR is distributed.
  -- When introducing SystemDataUpgrade as an Aspect role in a context, you should:
  --    * include Upgrader as an aspect role;
  --    * initialise LastHandledUpgrade to the version to be distributed but one!
  -- Then model your update using whatever state you need, by using "in state Upgrade<Major>_<Minor>_<Patch>"".
  thing ModelDataUpgrade
  thing SystemDataUpgrade
    indexed sys:UpgradeHook
    on entry
      do for Upgrader
        -- This is the version of the PDR that has been handled by the upgrade code.
        -- It is used to determine whether or not an upgrade is needed.
        -- The value is set to the current PDR version when the upgrade code has been run.
        -- If it is not set, it will be set to "0.0.0" on startup.
        LastHandledUpgrade = "0.0.0"
    property LastHandledUpgrade (String)
    -- OnStartup is guaranteed to change to false and then to true every time the system is started.
    state CheckUpgrades = sys:MySystem >> extern >> OnStartup
      -- LastHandledUpgrade < "3.1.3" and ("3.1.3" < PDRVersion  or PDRVersion == "3.1.3")
      state Upgrade_3_1_3 = callExternal util:IsLowerVersion( sys:UpgradeHook >> LastHandledUpgrade, "3.1.3" ) returns Boolean and 
        (callExternal util:IsLowerVersion( "3.1.3", callExternal util:SystemParameter( "PDRVersion" ) returns String) returns Boolean or
          ("3.1.3" == callExternal util:SystemParameter( "PDRVersion" ) returns String))
        state SwitchKey = (filter sys:TheWorld >> PerspectivesUsers with fills me) >> HasKey
          perspective of Upgrader
            perspective on filter sys:TheWorld >> PerspectivesUsers with fills me
              props (UserWithHasKey$HasKey) verbs (DeleteProperty, SetPropertyValue)
          on entry
            do for Upgrader
              letA
                therole <- filter sys:TheWorld >> PerspectivesUsers with fills me
              in
                UserWithHasKey$HasKey = true for therole
                LastHandledUpgrade = callExternal util:SystemParameter( "PDRVersion" ) returns String
                delete property HasKey from therole

  -- Used as model://perspectives.domains#System$RoleWithId$Id in the PDR code.
  thing RoleWithId
    -- PDRDEPENDENCY
    property Id = callExternal util:RoleIdentifier() returns String
  
  thing RoleWithName
    property Name (mandatory, String)
      readableName

  -- PDRDEPENDENCY
  -- Used to add chat to a context.  
  thing Chat
    property Messages (relational, String)
      messageProperty
    property Media (relational, String)
      mediaProperty
  
  user UserWithHasKey
    property HasKey (Boolean)

  -- PDRDEPENDENCY
  user WithCredentials
    -- | The role identifier of the filler of SocialEnvironment$Me - that is, the unique identifier of this user
    -- | in the Perspectives Universe (a PerspectivesUsers instance).
    -- | This includes the storage scheme!
    -- | A consequence of this design is that every account with an external service obtained through a Perspectives model
    -- | will have this identifier as user name.
    -- | Also, every account that has been established outside of Perspectives and must be registered with Perspectives,
    -- | should have this identifier as user name.
    -- PDRDEPENDENCY
    property UserName = SpecificUserName orElse callExternal util:BottomIdentifier() returns String
    -- property UserName = SpecificUserName orElse callExternal util:SystemIdentifier() returns String
    property SpecificUserName (String)
    -- PDRDEPENDENCY
    property Password (String)
    -- PDRDEPENDENCY
    property AuthorizedDomain (String)

  user Identifiable
      -- PDRDEPENDENCY
      property LastName (mandatory, String)
        readableName
      property FirstName (mandatory, String)
      -- If cancelled, the user's peers will stop synchronizing with him/her.
      -- PDRDEPENDENCY
      property Cancelled (Boolean)
      -- Having a PublicKey is a proxy for having an installation.
      -- A Persons instance without a keypair can fill User roles, but does not
      -- participate (yet) in the Perspectives Universe.
      -- the private key is never available in Perspectives data, only as an object in IndexedDB.
      -- PDRDEPENDENCY
      property PublicKey (String)
      -- PDRDEPENDENCY
      property TransportPublicKey (String)

  user Addressable
    property Street (String)
    property HouseNumber (String)
    property PostalCode (String)
    property City (String)
    property Country (String)
    property EmailAddress (Email)
    property Phone (String)
      -- pattern = "^(\\+|00)?[0-9]{1,3}[-. ]?[0-9]{1,4}[-. ]?[0-9]{1,4}[-. ]?[0-9]{1,9}$"

  ----------------------------------
  ---- ROLEWITHFILTER
  ---- This role should be used as an aspect role for roles to be presented with the `typeaheadfiller` widget, so that the widget can filter the presented options based on the value of FilterValue.
  ----------------------------------
  -- PDRDEPENDENCY
  thing RoleWithFilter
    property FilterValue (String)

  -- TheWorld is shared by everyone. It is identified by def:#TheWorld.
  case TheWorld
    indexed sys:TheWorld
    aspect sys:RootContext

    -- PDRDEPENDENCY
    user PerspectivesUsers (relational)
      aspect sys:Identifiable
      aspect sys:Addressable
      aspect sys:UserWithHasKey

      -- The unique key provided to each new participant in the Perspectives Trusted Network by one of his peers.
      -- It can be used to store a limited number of media files in the perspectives sharedfile storage.
      -- We don't want to hand out keys to users as seen by public users.
      -- PDRDEPENDENCY (actually, a MyContexts dependency)
      property SharedFileServerKey (String)
      state NoKey = (not HasKey) and (exists me >> SharedFileServerKey) and (not (callExternal util:BottomIdentifier() returns String matches regexp "^pub:.*"))
        on entry
          do for Initializer
            SharedFileServerKey = callExternal util:GetSharedFileServerKey( me >> SharedFileServerKey ) returns String
            HasKey = true

      perspective on PerspectivesUsers
        -- As this perspective is selfonly, it doesn't cause synchronization with peers.
        -- In other words: a PerspectivesUsers instance cannot see other PerspectivesUsers instances.
        selfonly
        props (SharedFileServerKey, HasKey) verbs (Consult)
    
    user NonPerspectivesUsers (relational)
      aspect sys:Identifiable
      aspect sys:Addressable
    
    -- PDRDEPENDENCY
    user Onlookers (relational)
      aspect sys:Identifiable
      aspect sys:Addressable
      aspect sys:UserWithHasKey

    -- PDRDEPENDENCY
    user Initializer = me
      perspective on PerspectivesUsers
        only (Create)
        props (Identifiable$PublicKey, Identifiable$TransportPublicKey, SharedFileServerKey, HasKey) verbs (SetPropertyValue, AddPropertyValue)
      -- Legacy: this perspective was necessary because Initializer created the Persons instance on installation of the PDR.
      perspective on sys:MySocialEnvironment >> Persons
        only (Create, Fill)
 
  -- MySocialEnvironment is the same on all of my devices.
    -- PDRDEPENDENCY
  case SocialEnvironment
    indexed sys:MySocialEnvironment
    -- SocialEnvironment, Me and Persons are created in the PDR (initSystem) for first installations,
    -- and via the identity document for subsequent installations.
    aspect sys:RootContext
    external 
      property MyIdentity (File)
      
    -- To fill other user roles: require Persons as user role filler if there is no need to consider a natural person
    -- to be a peer with whom one wants to synchronize. Require PerspectivesSystem$Users otherwise.
    -- Using Persons rather than TheWorld$PerspectivesUsers or TheWorld$NonPerspectivesUsers creates a layer of indirection
    -- that allows us to switch rather painlessly from NonPerspectivesuser to PerspectivesUsers.

    -- PDRDEPENDENCY
    user Persons (relational, unlinked) filledBy (PerspectivesUsers, NonPerspectivesUsers)
      aspect sys:RoleWithFilter
      -- We need to be able to filter Persons by LastName for the typeaheadfiller widget.
      -- NOTE: when LastName changes, FilterValue will not follow automatically.
      state HasLastName = exists LastName
        on entry
          do for Me
            FilterValue = LastName
      -- perspective on Me
      --   props (Cancelled, LastName, FirstName, PublicKey) verbs (Consult)
      state Unfilled = not exists binding
      state NonUser = binding >> roleType == [ role sys:TheWorld$NonPerspectivesUsers ]
      state User = binding >> roleType == [ role sys:TheWorld$PerspectivesUsers ]

    user Me (default) = me
      perspective on extern
        props (MyIdentity) verbs (Consult, SetPropertyValue)
        action ExportForAnotherInstallation
          letA
            text <- callExternal ser:SerialiseFor( [role model://perspectives.domains#System$SocialEnvironment$Me], context >> extern ) returns String
          in
            create file ("identity_of_" + context >> Me >> LastName + ".json") as "text/json" in MyIdentity
              text
      perspective on Me
        props (Cancelled, LastName, FirstName, PublicKey, TransportPublicKey) verbs (Consult, SetPropertyValue)
        action Cancel
          Cancelled = true
      perspective on Persons
        only (Create, Fill)
        props (FirstName, LastName) verbs (Consult)
        props (Cancelled, FilterValue) verbs (Consult, SetPropertyValue)
      perspective on OtherPersons
        only (Create, Fill)
        props (FirstName, LastName) verbs (Consult, SetPropertyValue)
      perspective on Peers
        props (FirstName, LastName) verbs (Consult)
        props (Cancelled, TransportPublicKey) verbs (Consult, SetPropertyValue)
      perspective on sys:TheWorld >> Onlookers
        only (Create, Remove)
        props (FirstName, LastName) verbs (Consult, SetPropertyValue)
      action AddOtherPerson
        letA 
          nuser <- create role NonPerspectivesUsers in sys:TheWorld
        in
          -- Het is de vraag of het perspectief tijdig is.
          bind nuser to Persons
      action AddOnlooker
        create role Onlookers in sys:TheWorld
      screen
        who
        what
          column
            row
              markdown <## Medegebruikers
                        Deze mensen zitten ook op MyContexts.
                        Kopieer iemand uit deze tabel als je gegevens met hem of haar
                        wilt delen.
                      >
            row
              table Peers
            row 
              markdown <## Andere personen
                        Deze mensen maken geen gebruik van MyContexts.
                        Je kunt geen gegevens met hen delen.
                        Voeg een nieuwe persoon toe met de actie [[action: AddOtherPerson| Voeg persoon toe]].
                      >
            row
              table OtherPersons
            row 
              markdown <## Alle personen
                        Kopieer iemand uit deze tabel als het niet uitmaakt of 
                        iemand wel of geen Perspectives gebruikt.
                      >
            row
              table Persons
                no roleverbs
            row 
              markdown <## Meekijkers
                        Gebruik een `Meekijker` voor rollen die een organisatie-perspectief representeren. 
                        Een `Meekijker` is geen persoon maar het is een programma dat toegestuurde gegevens opslaat 
                        in een relationele database zodat bevoegde medewerkers van die organisatie die gegevens kunnen inzien.
                        Voeg een nieuwe meekijker toe met de actie [[action: AddOnlooker| Voeg meekijker toe]].
                      >
            row
              table sys:TheWorld$Onlookers
                no roleverbs
        where


    user OtherPersons = sys:TheWorld >> NonPerspectivesUsers

    user Peers = filter sys:TheWorld >> PerspectivesUsers with not (callExternal util:RoleIdentifier( this ) returns String == "def:#serializationuser")

    -- We construct sys:Me in the PDR; me is constructed by SystemUser.
    user SystemUser = me
      perspective on Persons
        only (Create, Fill)
        props (FirstName, LastName) verbs (SetPropertyValue, Consult)
      -- Use this perspective to select a PerspectivesUsers instance to replace the filler of an instance of Persons
      -- that previously was filled by a NonPerspectivesUsers instance.
      perspective on sys:TheWorld >> PerspectivesUsers
        props (FirstName, LastName) verbs (Consult)
        props (Cancelled, TransportPublicKey) verbs (SetPropertyValue, Consult)
  
  -- PDRDEPENDENCY
  case PerspectivesSystem
    -- PDRDEPENDENCY
    indexed sys:MySystem
    aspect sys:RootContext
    aspect sys:ContextWithNotification
    aspect sys:ContextWithSettings

    state NoCaches = not exists SystemCaches
      on entry
        do for User
          create context Caches bound to SystemCaches

    state NoGlobalUpgradeHook = not exists GlobalUpgradeHook
      on entry
        do for User
          create role GlobalUpgradeHook
    
    -- This is for installations that come after the first one - but only if this is my own system!
    state NoSocialEnvironment = (not exists SocialEnvironment) and (exists sys:MySocialEnvironment) and User >> binding == me
      on entry
        do for User
          bind sys:MySocialEnvironment >> extern to SocialEnvironment

    -- TODO: User is niet beschikbaar als PerspectivesSystem wordt opgestart. Controleer of deze on entry acties wel worden uitgevoerd.
    aspect user sys:Upgrader

    on entry
      do for User
        create role RecoveryPoint
        create role SystemDataUpgrade
        MaxHistoryLength = 7 for extern

    external
      -- PDRDEPENDENCY
      property ConnectedToAMQPBroker (Boolean)
      -- PDRDEPENDENCY
      property CardClipBoard (String)
      property ShowLibraries (Boolean)
      property MyContextsVersion = callExternal util:SystemParameter( "MyContextsVersion" ) returns String
      property PDRVersion = callExternal util:SystemParameter( "PDRVersion" ) returns String
      -- E.g. '30-01-2024'. This property will be automatically changed right after midnight or as soon as the PDR starts up.
      property CurrentDate (Date)
      -- E.g. '13:00', 14:00', etc. This property will be automatically changed right after the hour or as soon as the PDR starts up.
      property CurrentHour (Time)
      property CurrentLanguage (String)
        enumeration = ("nl", "en")
        setting
      property PreviousLanguage (String)
        enumeration = ("nl", "en")
      -- PDRDEPENDENCY
      -- Should be true to show System, BrokerServices and CouchdbManagement from the user.
      property ShowSystemApps (Boolean)
        setting
      -- PDRDEPENDENCY
      property OnStartup (Boolean)
      -- PDRDEPENDENCY
      property Restart (Boolean)
      -- MYCONTEXTSDEPENDENCY
      property MaxHistoryLength (Number)
        setting

      state LanguageChanged = not (CurrentLanguage == PreviousLanguage)
        on entry
          do for User
            PreviousLanguage = CurrentLanguage
            callEffect util:SetCurrentLanguage( "currentLanguage", CurrentLanguage )

      view ShowLibraries (ShowLibraries)

    -- PDRDEPENDENCY
    -- To fill other user roles: require User if one wants to synchronize with the natural person 
    -- represented by that User. Require SocialEnvironment$Persons otherwise.
    -- Why fill User with Persons? Whenever we have a PerspectivesSystem$User instance, there is, 
    -- by construction, a PerspectivesUsers behind it. We do not need the extra indirection here.
    -- However, to be able to use Persons effectively when we don't care whether or not there is 
    -- a PerspectivesUsers behind it, we have to have Persons for PerspectivesUsers, too.

    -- If User is not filled with Persons, we can never fill a role that requires Persons with User. That may be inconvenient.
    -- OF WE MOETEN ME VULLEN MET PERSONS.
    -- TODO. WHAT ABOUT SOCIALENVIRONMENT$ME?
    user User (mandatory) filledBy (Persons + PerspectivesUsers)
      aspect sys:ContextWithNotification$NotifiedUser
      -- Credentials are used here to specify an optional remote store for the user's data. If the user has no credentials, the local store is used.
      aspect sys:WithCredentials

      -- PDRDEPENDENCY
      property Channel = (binder Initiator union binder ConnectedPartner) >> context >> extern >> ChannelDatabaseName
      -- User instances need not have a value for this property. It is used in the PDR to
      -- ensure serialisation of the User role.
      -- PDRDEPENDENCY
      property Id (String)
      -- property Id = callExternal util:RoleIdentifier() returns String
      -- PDRDEPENDENCY
      property BackupAutomatically (Boolean)
      -- Whether data are stored in IndexedDB or on a remote CouchDB server.
      property StoreDataRemotely (Boolean)

      -- PDRDEPENDENCY
      indexed sys:Me
      view VolledigeNaam (FirstName, LastName)
      perspective on User
        only (Create, Fill)
        props (LastName, FirstName, PublicKey, SpecificUserName, Password, AuthorizedDomain, BackupAutomatically, StoreDataRemotely) verbs (SetPropertyValue)
        props (Channel, UserName, SpecificUserName, Password, AuthorizedDomain, BackupAutomatically, StoreDataRemotely) verbs (Consult)
        action MoveDataToRemote
          callEffect cdb:MoveDataToRemote( AuthorizedDomain, UserName, Password )
          StoreDataRemotely = true
        action MoveDataToLocal
          callEffect cdb:MoveDataToLocal( )
          StoreDataRemotely = false
      perspective on WWWUser
        only (Create, Fill)
      perspective on StartContexts
        props (Name) verbs (Consult)
      perspective on PinnedContexts
        only (CreateAndFill, Remove, Delete)
      perspective on RecentContexts
        only (CreateAndFill, Remove, Delete)
        props (LastShownOnScreen) verbs (Consult, SetPropertyValue)
      perspective on Contacts
        props (FirstName, LastName) verbs (Consult, SetPropertyValue)
      perspective on ActiveContacts
        props (FirstName, LastName) verbs (Consult, SetPropertyValue)
      perspective on OutgoingInvitations >> binding >> context >> Inviter
        only (Create, Fill)
      perspective on OutgoingInvitations
        only (CreateAndFill, Remove, RemoveContext)
        props (InviterLastName) verbs (Consult)
      action CreateInvitation
        letA
          invitation <- create context Invitation bound to OutgoingInvitations
        in
          bind me to Inviter in invitation >> binding >> context
      perspective on External
        props (ShowLibraries, CurrentLanguage, PreviousLanguage, ShowSystemApps, OnStartup, Restart, MaxHistoryLength, ConnectedToAMQPBroker) verbs (Consult, SetPropertyValue)
        props (MyContextsVersion, PDRVersion, CurrentDate, CurrentHour) verbs (Consult)
      -- Notice that these roles are filled with the public version of VersionedModelManifest$External.
      -- We can actually only show properties that are in that perspective.
      perspective on ModelsInUse
        only (Create, CreateAndFill, Fill, RemoveFiller, Remove)
        props (ModelName, Description, Version, Patch, Build, ShouldNotBeRemoved, ModelToRemove, VersionName) verbs (Consult)
        props (InstalledPatch, InstalledBuild, UpdateOnBuild, DetachedFiller, ModelToRemove) verbs (SetPropertyValue)
        in object state Filled
          action Detach
            DetachedFiller = binding >> callExternal util:RoleIdentifier() returns String
            remove filler of origin
        in object state UnFilled
          action Reattach
            bind_ (roleinstance (sys:VersionedModelManifest$External) DetachedFiller) to origin
        in object state CanBeRemoved
          only (Remove)
          props (ModelName, Description, Version, Patch, Build, ShouldNotBeRemoved) verbs (Consult)
          action UnInstall
            remove role origin

      perspective on ModelsToUpdate
        props (ModelName, Description, Version) verbs (Consult)
        in object state InstallUpdate
          action InstallPatch
            callEffect cdb:UpdateModel( ModelToRemove, false )
            InstalledPatch = Patch
            InstalledBuild = Build
        in object state InstallBuild
          action UpdateBuild
            callEffect cdb:UpdateModel( ModelToRemove, false )
            InstalledBuild = Build
      perspective on BaseRepository
        props (Domain) verbs (Consult)
      perspective on Repositories
        only (CreateAndFill, Remove)
        props (Domain) verbs (Consult)
      perspective on PendingInvitations
        props (InviterLastName, Message) verbs (Consult)
      perspective on SystemCaches
        defaults
      action ResetInvertedQueryDatabase
        callEffect cdb:ClearAndFillInvertedQueriesDatabase()
      perspective on SocialEnvironment
        only (CreateAndFill, Fill)
      perspective on ItemsOnClipboard
        only (Create, Fill, Remove, Delete)
        props (Name) verbs (Consult)
        props (Selected, ClipboardData) verbs (SetPropertyValue, Consult)
      perspective on SelectedClipboardItem
        props (ClipboardData) verbs (Consult)
      perspective on Apps
        props (Name) verbs (Consult)
      perspective on SystemDataUpgrade
        only (Create, Fill)
      perspective on RecoveryPoint
        only (Create, Remove)
        props (InstancesLastSeq, ModelsLastSeq) verbs (Consult, SetPropertyValue)
        action RefreshRecoveryPoint
          InstancesLastSeq = callExternal cdb:RefreshRecoveryPoint( 
            callExternal sensor:ReadSensor( "entities", "identifier" ) returns String,
            InstancesLastSeq) returns String
          ModelsLastSeq = callExternal cdb:RefreshRecoveryPoint( 
            callExternal sensor:ReadSensor( "models", "identifier" ) returns String,
            ModelsLastSeq) returns String
        action RecoverFromRecoveryPoint
          callEffect cdb:RecoverFromRecoveryPoint( 
            callExternal sensor:ReadSensor( "entities", "identifier" ) returns String) 
          callEffect cdb:RecoverFromRecoveryPoint( 
            callExternal sensor:ReadSensor( "models", "identifier" ) returns String)
          Restart = true for context >> extern
      perspective on GlobalUpgradeHook
        only (Create, Fill)
        authoronly
        props (LastHandledUpgrade) verbs (Consult, SetPropertyValue)
      screen
        who 
          ActiveContacts
            master 
              without props (FirstName)
            detail
              props (FirstName, LastName) verbs (Consult)
        what
          tab "General"
            row 
              markdown <### Perspectives system
                        This is the Perspectives system, representing your installation.

                        * Create and accept invitations to connect with other users.
                        * Go to an App store to install a new App.
                        * To remove an App, remove the role instance from ModelsInUse.
                        * On the left, under **Who** you see your contacts.
                        >
            row  
              form External
                without props (ShowLibraries, CurrentLanguage, PreviousLanguage, MaxHistoryLength)
            row
              form RecoveryPoint
            row 
              form GlobalUpgradeHook
          tab "Data storage"
            when User >> StoreDataRemotely
              row
                markdown <### Remote data storage
                          You have chosen to store your data on a remote server.
                          If you want to store your data on your own device, use the action in the toolbar.
                          >
            row 
            when not User >> StoreDataRemotely
              row
                markdown <### Local data storage
                          You have chosen to store your data on your own device.
                          If you want to store your data on a remote server, use the action in the toolbar.
                          >
            row -- zonder deze lege rij wordt de volgende expressie onder de vorige geschaard, maar zonder conditie.
            row
              markdown <### Where do you want to store your data?
                        You can store your data on your own device, or on a server that you control.
                        If you want to store your data on a server, you need to provide the credentials for that server.
                        >
              form User
                with props (AuthorizedDomain, SpecificUserName, Password)
            when (exists User >> AuthorizedDomain) and (exists User >> Password)
              row 
                markdown <### Automatic remote backup
                          you can enable automatic remote backup. Data will be backed up to the server you specified in the previous form.
                          >
                form User
                  with props (BackupAutomatically)
        where
          OutgoingInvitations
            master
              markdown <#### Outgoing invitations
                        These are the invitations you have sent to other users.
                        Create a new invitation either in the main menu on the left, or by [[action: CreateInvitation|clicking here]].
                        >
            detail
          ModelsInUse
            master
              with props (VersionName)
              no roleverbs
            detail
              without props (DetachedFiller, ShouldNotBeRemoved)
          ModelsToUpdate
            master
              without props (ModelName, Description, Version)
            detail
          BaseRepository
            master
              markdown <#### Base Repository
                        This is the base repository of Perspectives.
                        It contains the models that are used to run Perspectives.
                        >
            detail
          Repositories
            master
              markdown <#### Repositories
                        These are the repositories that you have access to.
                        Open a repository to see the models it contains.
                        >
            detail
          PendingInvitations
            master
              without props (Message)
            detail

    context SocialEnvironment filledBy SocialEnvironment

    -- In effect, this will filter out the Serialization persona.
    user Contacts = filter (callExternal cdb:RoleInstances( "model://perspectives.domains#System$SocialEnvironment$Persons" ) returns sys:SocialEnvironment$Persons) with (exists PublicKey) and (not this == me)
    
    user ActiveContacts = filter Contacts with not Cancelled

    -- user Contacts = sys:MySocialEnvironment >> Persons

    -- PDRDEPENDENCY
    user Installer
      perspective on Installer
        only (Create, Fill)
      perspective on StartContexts
        only (Create, CreateAndFill, Remove, RemoveContext, Fill)
        props (Name, IsSystemModel) verbs (SetPropertyValue)
      perspective on IndexedContexts
        only (Create, Fill, Remove, RemoveContext)
        props (IndexedContexts$Name) verbs (SetPropertyValue)
      perspective on IndexedRoles
        only (Create, Fill, Remove, RemoveContext)
        props (IndexedRoles$Name) verbs (SetPropertyValue)
      perspective on BaseRepository
        only (CreateAndFill)
      perspective on SocialEnvironment
        only (CreateAndFill, Fill)
      perspective on ModelsInUse
        only (Create, CreateAndFill, Fill)
        props (InstalledPatch, InstalledBuild) verbs (SetPropertyValue)
        props (ModelToRemove) verbs (SetPropertyValue, Consult)


    -- PDRDEPENDENCY
    user WWWUser (mandatory) filledBy (Persons + PerspectivesUsers)
      perspective on User
        props (FirstName, LastName) verbs (Consult, SetPropertyValue)
      perspective on ItemsOnClipboard
        only (Create, Fill, Remove)
        props (Name, TypeName) verbs (Consult)
        props (Selected) verbs (SetPropertyValue, Consult)
      perspective on AllNotifications
        props (Message) verbs (Consult)
      perspective on PinnedContexts
        only (Remove)
      perspective on RecentContexts
        only (Remove, Delete)
        props (LastShownOnScreen) verbs (Consult)
      perspective on ActualRecentContexts

    context OutgoingInvitations (relational) filledBy Invitation

    context BaseRepository filledBy public ManifestCollection

    context Repositories (relational) filledBy public ManifestCollection

    context AllRepositories = BaseRepository union Repositories

    -- PDRDEPENDENCY
    context ModelsInUse (relational) filledBy public sys:VersionedModelManifest
      -- Includes a semantic version number. 
      -- The PDR will set this value to the value of VersionedModelManifest$External$VersionedModelURI, a ModelUri Stable.
      -- PDRDEPENDENCY
      property ModelToRemove (String)
      -- PDRDEPENDENCY
      property InstalledPatch (Number)
      -- PDRDEPENDENCY
      property InstalledBuild (Number)
      property UpdateOnBuild (Boolean)
      property DetachedFiller (String)
      state InstallBuild = UpdateOnBuild and InstalledBuild < Build
        on entry
          notify User
            "Installing build {Build} of { ModelName } (replacing {InstalledBuild})."
          do for User
            callEffect cdb:UpdateModel( ModelToRemove, false )
            InstalledBuild = Build

      state InstallUpdate = InstalledPatch < Patch
        on entry
          notify User
            "Installing a new patch for { ModelName }."
          do for User
            callEffect cdb:UpdateModel( ModelToRemove, false )
            InstalledPatch = Patch
      state Filled = exists binding
      state UnFilled = (not exists binding) and exists DetachedFiller
      state CanBeRemoved = not ShouldNotBeRemoved
          
      on exit
        -- notify User
        --   "Model {ModelToRemove} has been removed completely."
        do for User
          -- This removes, locally (not shared with peers), the model root context (its on exit may do model-specific cleanup), the model's indexed contexts and roles,
          -- the instances of IndexedContexts, IndexedRoles and StartContexts they fill, and finally the model itself from the local store.
          callDestructiveEffect cdb:RemoveModelFromLocalStore ( ModelToRemove )
    
    thing ModelsToUpdate = (filter ModelsInUse with isInState InstallUpdate or isInState InstallBuild)

    -- context ModelsToUpdate = filter ModelsInUse with 
    --   -- Compare the Patch part of the Semantic Versioning string (the least or rightmost part).
    --   callExternal util:SelectR( "\\.(\\d+)$", ModelToRemove ) returns Number
    --   -- Dit is gebaseerd op het verkeerde idee dat ik in een VersionedModel het patch deel zou aanpassen.
    --     < callExternal util:SelectR( "\\.(\\d+)$", Version ) returns Number

    -- All context types that have been declared to be 'indexed' have an instance that fills this role.
    -- PDRDEPENDENCY
    context IndexedContexts (mandatory, relational) filledBy sys:RootContext
      -- PDRDEPENDENCY
      property Name (mandatory, String)
        readableName

    -- All role types that have been declared to be 'indexed' have an instance that fills this role.
    -- PDRDEPENDENCY
    thing IndexedRoles (relational)
      -- PDRDEPENDENCY
      property Name (mandatory, String)
        readableName


    context Channels = User >> (binder Initiator union binder ConnectedPartner) >> context >> extern

    -- PDRDEPENDENCY
    -- StartContexts should be bound to Contexts that share an Aspect and that Aspect should have a name on the External role.
    -- These are the 'apps' of Perspectives.
    context StartContexts (relational) filledBy sys:RootContext

    -- PDRDEPENDENCY
    context Apps = letE
        showsystemapps <- not not extern >> ShowSystemApps
      in
        -- By default, if a StartContext has no value for IsSystemModel, that is interpreted as false.
        -- Hence `not IsSystemModel` will be true. In other words, by default all StartContexts are shown,
        -- irrespective of the value of ShowSystemApps.
        (filter StartContexts with ((not IsSystemModel) or showsystemapps)) >> binding

    context PendingInvitations = callExternal cdb:PendingInvitations() returns sys:Invitation$External

    thing Databases (mandatory, relational)
      -- Name is one of post, data, models.
      property Name (mandatory, String)
        readableName
      property Identifier (mandatory, String)

    -- A calculated role representing all available Notifications (from any context).
    thing AllNotifications = (callExternal cdb:RoleInstances( "model://perspectives.domains#System$ContextWithNotification$Notifications" ) returns sys:ContextWithNotification$Notifications)

    context AllSettings = (callExternal cdb:RoleInstances( "model://perspectives.domains#System$ContextWithSettings$External" ) returns sys:ContextWithSettings$External)

    -- PDRDEPENDENCY
    context PinnedContexts (relational)

    -- PDRDEPENDENCY
    context RecentContexts (relational) filledBy sys:RecentContext
      property LastShownOnScreen (DateTime)
    
    context ActualRecentContexts = RecentContexts >> binding

    context SystemCaches (mandatory) filledBy Caches

    aspect thing sys:ContextWithNotification$Notifications

    -- PDRDEPENDENCY
    -- Notice we do not have a restriction on the filler. This is because we want to be able to fill it with any role kind and type.
    thing ItemsOnClipboard (relational)
      state IsSelected = Selected
        on entry
          do for User
            letA
              -- We have to filter, because when there actually was another item that is selected, right now there are two!
              -- LET OP: ZODRA WE MODELLEN IN DE WWW GUI COMPILEREN (MET DE NIEUWE PDR) KAN DE CONSTRUCTIE MET >>= first VERVALLEN.
              previousselected <- filter context >> SelectedClipboardItem with not (this >>= first == origin)
            in
              Selected = false for previousselected

    -- PDRDEPENDENCY
      property Selected (Boolean)
    -- PDRDEPENDENCY
      property ClipboardData (String)
      property Name = callExternal util:SelectR( "\"cardTitle\":\"(.+?)\"", ClipboardData ) returns String
        readableName
      property TypeName = binding >> roleType >> translate
    
    -- PDRDEPENDENCY
    thing SelectedClipboardItem = filter ItemsOnClipboard with Selected

    thing RecoveryPoint
      property InstancesLastSeq (String)
      property ModelsLastSeq (String)
      on entry
        do for User
          InstancesLastSeq = ""
          ModelsLastSeq = ""
      state Startup = context >> extern >> OnStartup
        on entry
          do for User every 15 Minutes
            InstancesLastSeq = callExternal cdb:RefreshRecoveryPoint( 
              callExternal sensor:ReadSensor( "entities", "identifier" ) returns String,
              InstancesLastSeq) returns String
            ModelsLastSeq = callExternal cdb:RefreshRecoveryPoint( 
              callExternal sensor:ReadSensor( "models", "identifier" ) returns String,
              ModelsLastSeq) returns String

    -- Used to upgrade roles and properties of the PerspectivesSystem context.
    thing SystemDataUpgrade
      aspect sys:SystemDataUpgrade
      -- on entry of object state model://perspectives.domains#System$SystemDataUpgrade$CheckUpgrades$Upgrade3_0_9$NoRecoveryPoint
      --   do for User
      --     create role RecoveryPoint in context
    
    thing GlobalUpgradeHook filledBy sys:SystemDataUpgrade
      state Unfilled = not exists binding
        on entry
          do for User
            bind_ sys:UpgradeHook to origin

  -- A Collection of System Caches.
  case Caches
    aspect sys:ContextWithScreenState

    state NoCaches = not exists Cache
      on entry 
        do for Manager
          letA
            contextcache <- create role Cache
            rolecache <- create role Cache
            domeincache <- create role Cache
            querycache <- create role Cache
          in
            Name = "contextcache" for contextcache
            Name = "rolecache" for rolecache
            Name = "domaincache" for domeincache
            Name = "querycache" for querycache

    external
    
    user Manager = me
      perspective on Cache
        defaults

    thing Cache (relational)
      -- aspect sys:Settings
      property Name (String)
        readableName
      property Size (Number)
      -- property Limit (Number)
      --   setting
      -- property PreviousLimit (Number)
      -- state Changed = not (Limit == PreviousLimit)
      --   on entry
      --     do for User
      --       PreviousLimit = Limit
      --       callEffect util:IdbSet( Name, Limit )

      state StartReading = context >> extern >> IsOnScreen
        on entry
          do for Manager every 2 Seconds
            Size = callExternal sensor:ReadSensor ( Name, "size" ) returns Number


  -- Use this as an aspect in contexts that should store their own notifications.
  -- PDRDEPENDENCY
  case ContextWithNotification
    -- PDRDEPENDENCY
    context Notifications (relational)
      -- PDRDEPENDENCY
      property Message (String)
    user NotifiedUser
      perspective on Notifications
        only (Remove, Delete)
        props (Message) verbs (Consult)
        action DeleteNotifications
          delete role Notifications

  case ContextWithScreenState
    external 
      property IsOnScreen (Boolean)

  case PhysicalContext
    user UserWithAddress
      -- The public URL of the PDR of the UserWithAddress.
      -- PDRDEPENDENCY
      property Host (String)
      -- The port where Couchdb listens.
      -- PDRDEPENDENCY
      property Port (Number)
      -- The public URL of the RelayServer of the UserWithAddress
      -- PDRDEPENDENCY
      property RelayHost (String)
      -- The port where Couchdb listens on the RelayServer.
      -- PDRDEPENDENCY
      property RelayPort (String)

  case RecentContext

  -- A Channel is shared by just two users.
  -- PDRDEPENDENCY
  case Channel
    aspect sys:PhysicalContext
    external
      -- PDRDEPENDENCY
      property ChannelDatabaseName (mandatory, String)
    -- PDRDEPENDENCY
    user Initiator filledBy sys:PerspectivesSystem$User
      aspect sys:PhysicalContext$UserWithAddress
      perspective on ConnectedPartner
      perspective on Initiator
    -- PDRDEPENDENCY
    user ConnectedPartner filledBy sys:PerspectivesSystem$User
      -- The public URL of the PDR of the partner.
      aspect sys:PhysicalContext$UserWithAddress
      perspective on Initiator
      perspective on ConnectedPartner
    user Me = filter (Initiator union ConnectedPartner) with filledBy sys:Me
    user You = filter (Initiator union ConnectedPartner) with not filledBy sys:Me
        
  case RootContext
    -- PDRDEPENDENCY
    external
      property Name (mandatory, String)
        readableName
      property IsSystemModel (Boolean)
    -- PDRDEPENDENCY
    user RootUser filledBy sys:TheWorld$PerspectivesUsers

  -- PDRDEPENDENCY
  -- Used to declare an external role as bearing settings.
  -- The properties that have facet 'Settings' are the ones that are used to construct the settings panel in the client.
  case ContextWithSettings
    external

  case Invitation
    state NoInviter = not exists Inviter
    state NoInvitee = not exists Invitee >> binding
    state UnlockInvitation = extern >> CorrectCodeEntered

    external
      property SerialisedInvitation (File)
      property Addressing = "This is an invitation to connect, sent by " + InviterLastName + ". Please contact this person to retrieve the security code needed to unlock the invitation.\n"
      property Message (String)
        maxLength = 256
      property CompleteMessage = Addressing + Message
      property ConfirmationCode (Number)
      property EnteredCode (Number)
      property InviterLastName = context >> Inviter >> LastName
        readableName
      property IWantToInviteAnUnconnectedUser (Boolean)
      property CorrectCodeEntered = ConfirmationCode == EnteredCode
      state Message = exists Message
      -- Without a last name, the Inviter will not be serialised completely.
      state CreateInvitation = (exists ConfirmationCode) and (exists context >> Inviter >> LastName)
        on entry
          do for Inviter
            letA
              transaction <- callExternal ser:SerialiseFor( (filter origin >> context >> contextType >> roleTypes with (this == [role model://perspectives.domains#System$Invitation$Invitee]) or (specialisesRoleType model://perspectives.domains#System$Invitation$Invitee))) returns String
              invitation <- callExternal util:CreateInvitation( CompleteMessage, transaction, ConfirmationCode ) returns String
            in
              create file ("invitation_of_" + InviterLastName + ".json") as "text/json" in SerialisedInvitation for origin
                invitation

    user Inviter (mandatory) filledBy (Persons + PerspectivesUsers)
      perspective on Invitee
        props (FirstName, LastName, UserWithHasKey$HasKey) verbs (Consult)
      perspective on External
        props (Message, ConfirmationCode, SerialisedInvitation) verbs (SetPropertyValue, Consult)
        props (CompleteMessage) verbs (Consult)
        in object state Message
          action CreateInvitation
            ConfirmationCode = callExternal util:Random(100000, 999999) returns Number
      
      screen 
        who 
          Invitee
            master
              without props (FirstName, UserWithHasKey$HasKey)
            detail
              without props (UserWithHasKey$HasKey)
        what
          row 
            markdown <### Invite a new person to Perspectives
                      You can invite a person to Perspectives by sending an **invitation file**.
                      Enter a message. It will be appended to the standard message below.
                      After entering the message, an action button will appear to create the invitation file.
                      The button is shown with a lightning bolt icon.
                      Excecute the action and then download the file.
                      Send the file to the person you want to invite.
                      The file contains a security code that the person must enter to unlock the invitation.
                      After creating the file, the security code has apppeared, too.
                      Wait for the Invitee to contact you for the security code.
                      Only if you're sure the person who contacts you is the person you want to invite,
                      give him/her the security code.
                      After that, the person can fill the role of Invitee with his/her own data.
                      These will become available to you, too.
                      In this way you'll have established a connection in a safe way.
                      >
          row 
            form External
              without props (CompleteMessage, ConfirmationCode, SerialisedInvitation)
          row 
            form External
              without props (Message)
        where 

    -- Note. The Onlookers alternative is a hack. We need it for BrokerServices$AccountHolder,
    -- which we want to be able to fill with an Onlookers instance.
    user Invitee (mandatory) filledBy ((Persons + PerspectivesUsers), Onlookers)
      perspective on Inviter
        props (FirstName, LastName, UserWithHasKey$HasKey) verbs (Consult)
      perspective on extern
        props (InviterLastName, Message, ConfirmationCode, Addressing) verbs (Consult)
      screen
        who 
          Inviter
            master
              without props (FirstName, UserWithHasKey$HasKey)
            detail
              without props (UserWithHasKey$HasKey)
        what
          row 
            markdown <### Invitation to Perspectives
                      You have accepted this invitation to Perspectives.
                      >
          row 
            form External
              without props (Addressing, ConfirmationCode)
        where 
          -- The Guest will fill the Invitee role with his/her own data.
          -- The Guest will not be able to fill the Inviter role.

    -- Without the filter, the Inviter will count as Guest and its bot will fire for the Inviter, too.
    -- user Guest = (filter me with not fills (currentcontext >> Inviter))
    user Guest = me
      perspective on extern
        props (InviterLastName, Message, EnteredCode) verbs (Consult)
        props (EnteredCode) verbs (SetPropertyValue)
      perspective on Invitee
        props (FirstName, LastName) verbs (Consult)
        in context state NoInvitee
          only (Create, Fill)
          props (FirstName, LastName) verbs (Consult)
      perspective on Inviter
        only (Create, Fill)
        props (FirstName, LastName) verbs (Consult)
      in context state UnlockInvitation
        action AcceptInvitation
          bind me to Invitee
      screen
        who 
          Inviter
            master
              without props (FirstName)
            detail
          Invitee
            master
              without props (LastName)
            detail
        what
          row
            markdown <### Invitation to Perspectives
                      You have received an invitation to Perspectives.
                      To unlock the invitation, you must enter the security code that the Inviter has given you.
                      >
              when not External >> CorrectCodeEntered
            markdown <### Invitation to Perspectives
                      You have been invited to Perspectives.
                      If you want to accept the invitation, you must fill the Invitee role with your own data.
                      [[action: AcceptInvitation|Accept by clicking here]].
                      >
              when External >> CorrectCodeEntered
          row 
            form External
              without props (Addressing)
        where 
          -- The Guest will fill the Invitee role with his/her own data.
          -- The Guest will not be able to fill the Inviter role.

  -- To be used as Aspect in model:CouchdbManagement$Repository
  case ManifestCollection
    external
      -- This is the namespace of the models in this repository, but dots are replaced by underscores.
      -- It is computed from Repositories$NameSpace on creating the repository (CouchdbManagement)
      property NameSpace_ (mandatory, String)
      -- This we show on screen.
      property Domain = NameSpace_ >> callExternal util:Replace( "_", "." ) returns String
        readableName
    
    context Manifests (relational) filledBy ModelManifest
      -- This is the local name, unqualified, of the model, e.g. "JoopsModel" or "System".
      -- It must be entered through a form. We need it on this role so we can create an instance
      -- of ModelManifest with this name.
      property LocalModelName (String)

  case ModelManifest
    aspect sys:RootContext
    -- PDRDEPENDENCY
    external
      
      property Name = binder Manifests >> LocalModelName >>= first
        readableName
      property Description (mandatory, String)
      property IsLibrary (mandatory, Boolean)
      property IsSystemModel (Boolean)
      -- The value of this property will be set automatically by the Couchdb:VersionedModelManifest$Author.
      -- It must be a the name of the file in Couchdb (the _id value of the document), e.g. perspectives_domains-System.json (WITHOUT the version!)
      -- PDRDEPENDENCY
      property DomeinFileName (mandatory, String)
      property ModelCuid (String)
      
    context Versions (relational) filledBy VersionedModelManifest
      -- This value must be entered by the user. 
      -- We need it on this role so we can create an instance of VersionedModelManifest based on
      -- the Version value.
      property Version (mandatory, String)
        pattern = "^[0-9]+\\.[0-9]+(?:\\.dev)?$" "The form MAJOR.MINOR where both are integer numbers, or MAJOR.MINOR.dev."
      -- E.g. "System@1.0.0"
      property VersionedLocalModelName = (context >> extern >> binder Manifests >> (ModelCuid orElse LocalModelName) >>= first) + "@" + Versions$Version

  case VersionedModelManifest
    external
      property ModelName (functional) = binder Versions >> context >> extern >> binder Manifests >> LocalModelName
      property ShouldNotBeRemoved (functional) = binder Versions >> context >> extern >> ModelManifest$External$IsSystemModel
      property Description (mandatory, String)
        minLength = 81
      -- Notice that we have to register the DomeinFileName on the context role in the collection (ModelManifest$Versions),
      -- to serve in the pattern that creates a DNS URI, so it can be a public resource.
      -- PDRDEPENDENCY
      property DomeinFileName (functional) = binder Versions >> context >> extern >> ModelManifest$External$DomeinFileName
      property Version (functional)        = binder Versions >> Versions$Version
      -- PDRDEPENDENCY
      property VersionedDomeinFileName = DomeinFileName + "@" + Version
      property VersionName = ModelName + "@" + Version
        readableName
      -- PDRDEPENDENCY
      property Patch (Number)
      -- PDRDEPENDENCY
      property Build (Number)
    user Visitor = me
      perspective on extern
        props (Description, DomeinFileName) verbs (Consult)
