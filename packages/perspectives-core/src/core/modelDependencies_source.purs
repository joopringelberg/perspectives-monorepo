module Perspectives.ModelDependenciesSource where

-- | This module contains all Arc identifiers that are used in the PDR source code.
-- | None of these identifiers can be changed in their models without breaking the PDR.
-- | Relevant models are:
-- |    * model://perspectives.domains#System
-- |    * model://perspectives.domains#CouchdbManagement
-- |    * model://perspectives.domains#BrokerServices

------------------------------------------------------------------------------------
-- SYSTEM
------------------------------------------------------------------------------------

perspectivesUsers :: String
perspectivesUsers = "model://perspectives.domains#System$TheWorld$PerspectivesUsers"

nonPerspectivesUsers :: String
nonPerspectivesUsers = "model://perspectives.domains#System$TheWorld$NonPerspectivesUsers"

onlookers :: String
onlookers = "model://perspectives.domains#System$TheWorld$Onlookers"

identifiableLastName :: String
identifiableLastName = "model://perspectives.domains#System$Identifiable$LastName"

identifiableFirstName :: String
identifiableFirstName = "model://perspectives.domains#System$Identifiable$FirstName"

theWorld :: String
theWorld = "model://perspectives.domains#System$TheWorld"

theWorldInitializer :: String
theWorldInitializer = "model://perspectives.domains#System$TheWorld$Initializer"

perspectivesUsersCancelled :: String
perspectivesUsersCancelled = "model://perspectives.domains#System$Identifiable$Cancelled"

perspectivesUsersPublicKey :: String
perspectivesUsersPublicKey = "model://perspectives.domains#System$Identifiable$PublicKey"

perspectivesUsersTransportPublicKey :: String
perspectivesUsersTransportPublicKey = "model://perspectives.domains#System$Identifiable$TransportPublicKey"

modelDataUpgrade :: String
modelDataUpgrade = "model://perspectives.domains#System$ModelDataUpgrade"

socialEnvironment :: String
socialEnvironment = "model://perspectives.domains#System$SocialEnvironment"

mySocialEnvironment :: String
mySocialEnvironment = "model://perspectives.domains#System$MySocialEnvironment"

socialEnvironmentPersons :: String
socialEnvironmentPersons = "model://perspectives.domains#System$SocialEnvironment$Persons"

socialEnvironmentMe :: String
socialEnvironmentMe = "model://perspectives.domains#System$SocialEnvironment$Me"

socialEnvironmentSystemUser :: String
socialEnvironmentSystemUser = "model://perspectives.domains#System$SocialEnvironment$SystemUser"

systemModelName :: String
systemModelName = "model://perspectives.domains#tiodn6tcyc" -- System

repositoryRegistryModelName :: String
repositoryRegistryModelName = "model://perspectives.domains#k1bnh6wqk9" -- RepositoryRegistry

sysMe :: String
sysMe = "model://perspectives.domains#System$Me"

mySystem :: String
mySystem = "model://perspectives.domains#System$MySystem"

theSystem :: String
theSystem = "model://perspectives.domains#System$PerspectivesSystem"

sysUser :: String
sysUser = "model://perspectives.domains#System$PerspectivesSystem$User"

wwwUser :: String
wwwUser = "model://perspectives.domains#System$PerspectivesSystem$WWWUser"

backupAutomatically :: String
backupAutomatically = "model://perspectives.domains#System$PerspectivesSystem$User$BackupAutomatically"

idProperty :: String
idProperty = "model://perspectives.domains#System$PerspectivesSystem$User$Id"

modelsInUse :: String
modelsInUse = "model://perspectives.domains#System$PerspectivesSystem$ModelsInUse"

apps :: String
apps = "model://perspectives.domains#System$PerspectivesSystem$Apps"

modelToRemove :: String
modelToRemove = "model://perspectives.domains#System$PerspectivesSystem$ModelsInUse$ModelToRemove"

connectedToAMQPBroker :: String
connectedToAMQPBroker = "model://perspectives.domains#System$PerspectivesSystem$External$ConnectedToAMQPBroker"

currentSystemHour :: String
currentSystemHour = "model://perspectives.domains#System$PerspectivesSystem$External$CurrentHour"

currentSystemDate :: String
currentSystemDate = "model://perspectives.domains#System$PerspectivesSystem$External$CurrentDate"

cardClipBoard :: String
cardClipBoard = "model://perspectives.domains#System$PerspectivesSystem$External$CardClipBoard"

currentLanguage :: String
currentLanguage = "model://perspectives.domains#System$PerspectivesSystem$External$CurrentLanguage"

previousLanguage :: String
previousLanguage = "model://perspectives.domains#System$PerspectivesSystem$External$PreviousLanguage"

isOnScreen :: String
isOnScreen = "model://perspectives.domains#System$ContextWithScreenState$External$IsOnScreen"

lastShownOnScreen :: String
lastShownOnScreen = "model://perspectives.domains#System$PerspectivesSystem$RecentContexts$LastShownOnScreen"

restart :: String
restart = "model://perspectives.domains#System$PerspectivesSystem$External$Restart"

onStartUp :: String
onStartUp = "model://perspectives.domains#System$PerspectivesSystem$External$OnStartup"

userChannel :: String
userChannel = "model://perspectives.domains#System$PerspectivesSystem$User$Channel"

roleWithId :: String
roleWithId = "model://perspectives.domains#System$RoleWithId$Id"

installer :: String
installer = "model://perspectives.domains#System$PerspectivesSystem$Installer"

baseRepository :: String
baseRepository = "model://perspectives.domains#System$PerspectivesSystem$BaseRepository"

itemsOnClipboard :: String
itemsOnClipboard = "model://perspectives.domains#System$PerspectivesSystem$ItemsOnClipboard"

itemOnClipboardSelected :: String
itemOnClipboardSelected = "model://perspectives.domains#System$PerspectivesSystem$ItemsOnClipboard$Selected"

itemOnClipboardClipboardData :: String
itemOnClipboardClipboardData = "model://perspectives.domains#System$PerspectivesSystem$ItemsOnClipboard$ClipboardData"

itemOnClipboardName :: String
itemOnClipboardName = "model://perspectives.domains#System$PerspectivesSystem$ItemsOnClipboard$Name"

selectedClipboardItem :: String
selectedClipboardItem = "model://perspectives.domains#System$PerspectivesSystem$SelectedClipboardItem"

chatAspect :: String
chatAspect = "model://perspectives.domains#System$Chat"

-- | The Filter role aspect. Roles that carry this aspect have a FilterValue property
-- | which can be used to find them via the filterValueView.
-- | NOTE: these URIs must match the actual URIs generated for the Filter aspect
-- | and its FilterValue property in the System model ARC source.
filterAspect :: String
filterAspect = "model://perspectives.domains#System$RoleWithFilter"

filterValueProperty :: String
filterValueProperty = "model://perspectives.domains#System$RoleWithFilter$FilterValue"

recentContexts :: String
recentContexts = "model://perspectives.domains#System$PerspectivesSystem$RecentContexts"

pinnedContexts :: String
pinnedContexts = "model://perspectives.domains#System$PerspectivesSystem$PinnedContexts"

startContexts :: String
startContexts = "model://perspectives.domains#System$PerspectivesSystem$StartContexts"

------------------------------------------------------------------------------------
-- ROOTCONTEXT
------------------------------------------------------------------------------------
rootContext :: String
rootContext = "model://perspectives.domains#System$RootContext$External"

rootUser :: String
rootUser = "model://perspectives.domains#System$RootContext$RootUser"

isSystemModel :: String
isSystemModel = "model://perspectives.domains#System$RootContext$External$IsSystemModel"

rootName :: String
rootName = "model://perspectives.domains#System$RootContext$External$Name"

------------------------------------------------------------------------------------
-- INVITATION
------------------------------------------------------------------------------------
invitation :: String
invitation = "model://perspectives.domains#System$Invitation$External"

------------------------------------------------------------------------------------
-- NOTIFICATION
------------------------------------------------------------------------------------
contextWithNotification :: String
contextWithNotification = "model://perspectives.domains#System$ContextWithNotification"

notifications :: String
notifications = "model://perspectives.domains#System$ContextWithNotification$Notifications"

notificationMessage :: String
notificationMessage = "model://perspectives.domains#System$ContextWithNotification$Notifications$Message"

------------------------------------------------------------------------------------
-- SETTINGS
------------------------------------------------------------------------------------
settings :: String
settings = "model://perspectives.domains#System$ContextWithSettings$External"

allSettings :: String
allSettings = "model://perspectives.domains#System$PerspectivesSystem$AllSettings"

------------------------------------------------------------------------------------
-- MODEL
------------------------------------------------------------------------------------
indexedRole :: String
indexedRole = "model://perspectives.domains#System$PerspectivesSystem$IndexedRoles"

indexedRoleName :: String
indexedRoleName = "model://perspectives.domains#System$PerspectivesSystem$IndexedRoles$Name"

indexedContext :: String
indexedContext = "model://perspectives.domains#System$PerspectivesSystem$IndexedContexts"

-- TODO: This Role is no longer used in the model, but it is still used in code.
indexedContextFuzzies :: String
indexedContextFuzzies = "model://perspectives.domains#System$PerspectivesSystem$IndexedContextsFuzzies"

indexedContextName :: String
indexedContextName = "model://perspectives.domains#System$PerspectivesSystem$IndexedContexts$Name"

modelManifest :: String
modelManifest = "model://perspectives.domains#System$ModelManifest$External"

domeinFileName :: String
domeinFileName = "model://perspectives.domains#System$ModelManifest$External$DomeinFileName"

domeinFileNameOnVersionedModelManifest :: String
domeinFileNameOnVersionedModelManifest = "model://perspectives.domains#System$VersionedModelManifest$External$DomeinFileName"

domeinFileNameWithVersion :: String
domeinFileNameWithVersion = "model://perspectives.domains#System$VersionedModelManifest$External$VersionedDomeinFileName"

patch :: String
patch = "model://perspectives.domains#System$VersionedModelManifest$External$Patch"

build :: String
build = "model://perspectives.domains#System$VersionedModelManifest$External$Build"

installedPatch :: String
installedPatch = "model://perspectives.domains#System$PerspectivesSystem$ModelsInUse$InstalledPatch"

installedBuild :: String
installedBuild = "model://perspectives.domains#System$PerspectivesSystem$ModelsInUse$InstalledBuild"

localModelNameProperty :: String
localModelNameProperty = "model://perspectives.domains#System$ManifestCollection$Manifests$LocalModelName"

modelCuidProperty :: String
modelCuidProperty = "model://perspectives.domains#System$ModelManifest$External$ModelCuid"

------------------------------------------------------------------------------------
-- COUCHDBMANAGEMENT
------------------------------------------------------------------------------------
couchdbManagementModelName :: String
couchdbManagementModelName = "model://perspectives.domains#xyfxpg3lzq" -- CouchdbManagement

versionToInstall :: String
versionToInstall = "model://perspectives.domains#CouchdbManagement$ModelManifest$External$VersionToInstall"

modelURI :: String
modelURI = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External$ModelURI"

versionedModelURI :: String
versionedModelURI = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External$VersionedModelURI"

conversationSources :: String
conversationSources = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ConversationSources"

conversationSourceDocumentName :: String
conversationSourceDocumentName = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ConversationSources$DocumentName"

conversationSourceDocumentKind :: String
conversationSourceDocumentKind = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ConversationSources$DocumentKind"

conversationSourceContextType :: String
conversationSourceContextType = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ConversationSources$ContextType"

conversationSourceYaml :: String
conversationSourceYaml = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ConversationSources$ConversationYaml"

conversationSourceLastYamlChangeDT :: String
conversationSourceLastYamlChangeDT = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ConversationSources$LastYamlChangeDT"

modelURIReadable :: String
modelURIReadable = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External$ModelURIReadable"

versionedModelManifestModelCuid :: String
versionedModelManifestModelCuid = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External$ModelCuid"

versionedModelManifestPublished :: String
versionedModelManifestPublished = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External$Published"

modelDependency :: String
modelDependency = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ModelDependency"

modelDependencyModelId :: String
modelDependencyModelId = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ModelDependency$ModelId"

modelDependencyDeclaredRequirement :: String
modelDependencyDeclaredRequirement = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ModelDependency$DeclaredRequirement"

modelDependencyResolvedModel :: String
modelDependencyResolvedModel = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ModelDependency$ResolvedModel"

modelDependencyResolvedVersion :: String
modelDependencyResolvedVersion = "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$ModelDependency$ResolvedVersion"

manifestsRole :: String
manifestsRole = "model://perspectives.domains#CouchdbManagement$Repository$Manifests"

------------------------------------------------------------------------------------
-- INVITATION
------------------------------------------------------------------------------------

-- TODO, IMPORTANT! this type is no longer implemented in model:System, but it is used in code.
privateChannel :: String
privateChannel = "model://perspectives.domains#System$Invitation$PrivateChannel"

------------------------------------------------------------------------------------
-- CHANNEL
------------------------------------------------------------------------------------
channelInitiator :: String
channelInitiator = "model://perspectives.domains#System$Channel$Initiator"

channel :: String
channel = "model://perspectives.domains#System$Channel"

channelDatabase :: String
channelDatabase = "model://perspectives.domains#System$Channel$External$ChannelDatabaseName"

channelPartner :: String
channelPartner = "model://perspectives.domains#System$Channel$ConnectedPartner"

------------------------------------------------------------------------------------
-- PHYSICALCONTEXT
------------------------------------------------------------------------------------
addressHost :: String
addressHost = "model://perspectives.domains#System$PhysicalContext$UserWithAddress$Host"

addressPort :: String
addressPort = "model://perspectives.domains#System$PhysicalContext$UserWithAddress$Port"

addressRelayHost :: String
addressRelayHost = "model://perspectives.domains#System$PhysicalContext$UserWithAddress$RelayHost"

addressRelayPort :: String
addressRelayPort = "model://perspectives.domains#System$PhysicalContext$UserWithAddress$RelayPort"

------------------------------------------------------------------------------------
-- BROKERSERVICES
------------------------------------------------------------------------------------
brokerService :: String
brokerService = "model://perspectives.domains#BrokerServices$BrokerService"

myBrokers :: String
myBrokers = "model://perspectives.domains#BrokerServices$MyBrokers"

brokerServiceAccounts :: String
brokerServiceAccounts = "model://perspectives.domains#BrokerServices$BrokerService$Accounts"

brokerServiceContractInUse :: String
brokerServiceContractInUse = "model://perspectives.domains#BrokerServices$BrokerServices$ContractInUse"

brokerEndpoint :: String
brokerEndpoint = "model://perspectives.domains#BrokerServices$BrokerContract$External$Url"

brokerServiceExchange :: String
brokerServiceExchange = "model://perspectives.domains#BrokerServices$BrokerContract$External$Exchange"

brokerContract :: String
brokerContract = "model://perspectives.domains#BrokerServices$BrokerContract"

accountHolder :: String
accountHolder = "model://perspectives.domains#BrokerServices$BrokerContract$AccountHolder"

accountHolderName :: String
accountHolderName = "model://perspectives.domains#BrokerServices$BrokerContract$AccountHolder$AccountName"

accountHolderPassword :: String
accountHolderPassword = "model://perspectives.domains#BrokerServices$BrokerContract$AccountHolder$AccountPassword"

accountHolderQueueName :: String
accountHolderQueueName = "model://perspectives.domains#BrokerServices$BrokerContract$External$CurrentQueueName"

-- "model:perspectives.domains#Couchdb$ContextInstances"

------------------------------------------------------------------------------------
-- AUTHENTICATION
------------------------------------------------------------------------------------
userWithCredentials :: String
userWithCredentials = "model://perspectives.domains#System$WithCredentials"

userWithCredentialsUsername :: String
userWithCredentialsUsername = "model://perspectives.domains#System$WithCredentials$UserName"

userWithCredentialsPassword :: String
userWithCredentialsPassword = "model://perspectives.domains#System$WithCredentials$Password"

userWithCredentialsAuthorizedDomain :: String
userWithCredentialsAuthorizedDomain = "model://perspectives.domains#System$WithCredentials$AuthorizedDomain"

------------------------------------------------------------------------------------
-- BODIESWITHACCOUNTS
------------------------------------------------------------------------------------
bodiesWithAccountsModelName :: String
bodiesWithAccountsModelName = "model://perspectives.domains#bxxptg50jp" -- BodiesWithAccounts

------------------------------------------------------------------------------------
-- SHAREDFILESERVICES
------------------------------------------------------------------------------------
sharedFileServices :: String
sharedFileServices = "model://perspectives.domains#xjrfkxrzyt" -- SharedFileServices

mySharedFileServices :: String
mySharedFileServices = "model://perspectives.domains#SharedFileServices$MySharedFileServices"

actualSharedFileServer :: String
actualSharedFileServer = "model://perspectives.domains#SharedFileServices$SharedFileServices$ActualSharedFileServer"

fileShareCredentials :: String
fileShareCredentials = "model://perspectives.domains#SharedFileServices$SharedFileService$FileShareCredentials"

------------------------------------------------------------------------------------
-- USED IN TESTS
------------------------------------------------------------------------------------
outgoingInvitationsType :: String
outgoingInvitationsType = "model://perspectives.domains#System$PerspectivesSystem$OutgoingInvitations"

inviterType :: String
inviterType = "model://perspectives.domains#System$Invitation$Inviter"

inviteeType :: String
inviteeType = "model://perspectives.domains#System$Invitation$Invitee"

invitationGuestType :: String
invitationGuestType = "model://perspectives.domains#System$Invitation$Guest"

invitationMessageProp :: String
invitationMessageProp = "model://perspectives.domains#System$Invitation$External$Message"

serialisedInvitationProp :: String
serialisedInvitationProp = "model://perspectives.domains#System$Invitation$External$SerialisedInvitation"

------------------------------------------------------------------------------------
-- HELPPROJECT
------------------------------------------------------------------------------------
helpProject :: String
helpProject = "model://perspectives.domains#HelpProject$HelpProject"

helpProjectModel :: String
helpProjectModel = "model://perspectives.domains#HelpProject$HelpProject$Model"

conversationBranches :: String
conversationBranches = "model://perspectives.domains#HelpProject$HelpProject$ConversationBranches"

conversationText :: String
conversationText = "model://perspectives.domains#HelpProject$ConversationBranch$External$ConversationText"

conversationBranchecontextType :: String
conversationBranchecontextType = "model://perspectives.domains#HelpProject$ConversationBranch$External$ContextType"

conversationBranchIdentifier :: String
conversationBranchIdentifier = "model://perspectives.domains#HelpProject$ConversationBranch$External$ConversationLabel"
