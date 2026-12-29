module Perspectives.ModelDependencies where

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
perspectivesUsers = "model://perspectives.domains#tiodn6tcyc$xzummxis57$v8palo8w28"

nonPerspectivesUsers :: String
nonPerspectivesUsers = "model://perspectives.domains#tiodn6tcyc$xzummxis57$hs8prklioh"

onlookers :: String
onlookers = "model://perspectives.domains#tiodn6tcyc$xzummxis57$vycnk9go0o"

identifiableLastName :: String
identifiableLastName = "model://perspectives.domains#tiodn6tcyc$xku8d2dtb7$xdi1iix1mm"

identifiableFirstName :: String
identifiableFirstName = "model://perspectives.domains#tiodn6tcyc$xku8d2dtb7$iyg9tyrxkt"

theWorld :: String
theWorld = "model://perspectives.domains#tiodn6tcyc$xzummxis57$mpzyw05z7y"

theWorldInitializer :: String
theWorldInitializer = "model://perspectives.domains#tiodn6tcyc$xzummxis57$orys2fz4uu"

perspectivesUsersCancelled :: String
perspectivesUsersCancelled = "model://perspectives.domains#tiodn6tcyc$xku8d2dtb7$zde6sowhf0"

perspectivesUsersPublicKey :: String
perspectivesUsersPublicKey = "model://perspectives.domains#tiodn6tcyc$xku8d2dtb7$atijsr67hl"

perspectivesUsersTransportPublicKey :: String
perspectivesUsersTransportPublicKey = "model://perspectives.domains#tiodn6tcyc$xku8d2dtb7$l6efjjgjpi"

modelDataUpgrade :: String
modelDataUpgrade = "model://perspectives.domains#tiodn6tcyc$s9ayjqlfrd"

socialEnvironment :: String
socialEnvironment = "model://perspectives.domains#tiodn6tcyc$v39ynwzgqa"

mySocialEnvironment :: String
mySocialEnvironment = "model://perspectives.domains#tiodn6tcyc$v39ynwzgqa$zmy4ibqctb"

socialEnvironmentPersons :: String
socialEnvironmentPersons = "model://perspectives.domains#tiodn6tcyc$v39ynwzgqa$i1vm2kn9bh"

socialEnvironmentMe :: String
socialEnvironmentMe = "model://perspectives.domains#tiodn6tcyc$v39ynwzgqa$robf7hy8p0"

socialEnvironmentSystemUser :: String
socialEnvironmentSystemUser = "model://perspectives.domains#tiodn6tcyc$v39ynwzgqa$j5rm1oa0oq"

systemModelName :: String
systemModelName = "model://perspectives.domains#tiodn6tcyc" -- System

repositoryRegistryModelName :: String
repositoryRegistryModelName = "model://perspectives.domains#k1bnh6wqk9" -- RepositoryRegistry

sysMe :: String
sysMe = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$auftu9ldl2$smvtnanqq6"

mySystem :: String
mySystem = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$msufk1679v"

theSystem :: String
theSystem = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c"

sysUser :: String
sysUser = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$auftu9ldl2"

wwwUser :: String
wwwUser = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$dfznphx78w"

backupAutomatically :: String
backupAutomatically = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$auftu9ldl2$ut7iyjcrnq"

idProperty :: String
idProperty = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$auftu9ldl2$hjk0vdu7pc"

modelsInUse :: String
modelsInUse = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$ikjc543of4"

apps :: String
apps = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$lmo838ttwi"

modelToRemove :: String
modelToRemove = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$ikjc543of4$s5mfnho8f6"

connectedToAMQPBroker :: String
connectedToAMQPBroker = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$External$fa87gc7pib"

currentSystemHour :: String
currentSystemHour = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$External$w1ssj5gb64"

currentSystemDate :: String
currentSystemDate = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$External$rxi6fo4opx"

cardClipBoard :: String
cardClipBoard = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$External$g4032kuj7v"

currentLanguage :: String
currentLanguage = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$External$gwccl51y21"

previousLanguage :: String
previousLanguage = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$External$oezfz7hglm"

isOnScreen :: String
isOnScreen = "model://perspectives.domains#tiodn6tcyc$rmg5g1jus3$External$r9unsp62y1"

lastShownOnScreen :: String
lastShownOnScreen = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$chuol755yg$rwqvzugh3a"

restart :: String
restart = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$External$f7lead49tt"

onStartUp :: String
onStartUp = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$External$yjnjkuq1fc"

userChannel :: String
userChannel = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$auftu9ldl2$p2sny66efo"

roleWithId :: String
roleWithId = "model://perspectives.domains#tiodn6tcyc$py3zsx3ml2$yh0db2coqa"

installer :: String
installer = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$nieke8u051"

baseRepository :: String
baseRepository = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$xrydjxm0m6"

itemsOnClipboard :: String
itemsOnClipboard = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$ekp6twrmdc"

itemOnClipboardSelected :: String
itemOnClipboardSelected = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$ekp6twrmdc$d5vwugvat8"

itemOnClipboardClipboardData :: String
itemOnClipboardClipboardData = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$ekp6twrmdc$d5ddja2trj"

itemOnClipboardName :: String
itemOnClipboardName = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$ekp6twrmdc$hfbdvmb9r5"

selectedClipboardItem :: String
selectedClipboardItem = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$ji08fj0bye"

chatAspect :: String
chatAspect = "model://perspectives.domains#tiodn6tcyc$s6roz183wh"

-- | The Filter role aspect. Roles that carry this aspect have a FilterValue property
-- | which can be used to find them via the filterValueView.
-- | NOTE: these URIs must match the actual URIs generated for the Filter aspect
-- | and its FilterValue property in the System model ARC source.
filterAspect :: String
filterAspect = "model://perspectives.domains#tiodn6tcyc$x96ouy1wig"

filterValueProperty :: String
filterValueProperty = "model://perspectives.domains#tiodn6tcyc$x96ouy1wig$iakqeqsarz"

recentContexts :: String
recentContexts = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$chuol755yg"

pinnedContexts :: String
pinnedContexts = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$x52ziv2d1i"

startContexts :: String
startContexts = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$n5t6vtg4xx"

------------------------------------------------------------------------------------
-- ROOTCONTEXT
------------------------------------------------------------------------------------
rootContext :: String
rootContext = "model://perspectives.domains#tiodn6tcyc$z7jzcnhx0j$External"

rootUser :: String
rootUser = "model://perspectives.domains#tiodn6tcyc$z7jzcnhx0j$xa7m95e3at"

isSystemModel :: String
isSystemModel = "model://perspectives.domains#tiodn6tcyc$z7jzcnhx0j$External$kznunb7kge"

rootName :: String
rootName = "model://perspectives.domains#tiodn6tcyc$z7jzcnhx0j$External$psjt7pp46v"

------------------------------------------------------------------------------------
-- INVITATION
------------------------------------------------------------------------------------
invitation :: String
invitation = "model://perspectives.domains#tiodn6tcyc$nkllrx0n2x$External"

------------------------------------------------------------------------------------
-- NOTIFICATION
------------------------------------------------------------------------------------
contextWithNotification :: String
contextWithNotification = "model://perspectives.domains#tiodn6tcyc$w5l42i0gk4"

notifications :: String
notifications = "model://perspectives.domains#tiodn6tcyc$w5l42i0gk4$qj53ocobq1"

notificationMessage :: String
notificationMessage = "model://perspectives.domains#tiodn6tcyc$w5l42i0gk4$qj53ocobq1$gnbvtwfm3d"

------------------------------------------------------------------------------------
-- SETTINGS
------------------------------------------------------------------------------------
settings :: String
settings = "model://perspectives.domains#tiodn6tcyc$ld353u5zzp$External"

allSettings :: String
allSettings = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$o9htt4std6"

------------------------------------------------------------------------------------
-- MODEL
------------------------------------------------------------------------------------
indexedRole :: String
indexedRole = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$av4pglf4vc"

indexedRoleName :: String
indexedRoleName = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$av4pglf4vc$oh30a93epb"

indexedContext :: String
indexedContext = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$oxmvuvcfjv"

-- TODO: This Role is no longer used in the model, but it is still used in code.
indexedContextFuzzies :: String
indexedContextFuzzies = "model://perspectives.domains#System$PerspectivesSystem$IndexedContextsFuzzies"

indexedContextName :: String
indexedContextName = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$oxmvuvcfjv$iwoplexno7"

modelManifest :: String
modelManifest = "model://perspectives.domains#tiodn6tcyc$huw4rt0uj8$External"

domeinFileName :: String
domeinFileName = "model://perspectives.domains#tiodn6tcyc$huw4rt0uj8$External$s8g5zgdnzg"

domeinFileNameOnVersionedModelManifest :: String
domeinFileNameOnVersionedModelManifest = "model://perspectives.domains#tiodn6tcyc$mo66to1n9c$External$kpz5vhpz0n"

domeinFileNameWithVersion :: String
domeinFileNameWithVersion = "model://perspectives.domains#tiodn6tcyc$mo66to1n9c$External$vm82xl40mj"

patch :: String
patch = "model://perspectives.domains#tiodn6tcyc$mo66to1n9c$External$ijlb1ixfjo"

build :: String
build = "model://perspectives.domains#tiodn6tcyc$mo66to1n9c$External$bxlapsi9qh"

installedPatch :: String
installedPatch = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$ikjc543of4$rwq7tydj0u"

installedBuild :: String
installedBuild = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$ikjc543of4$g3nqpdejmj"

localModelNameProperty :: String
localModelNameProperty = "model://perspectives.domains#tiodn6tcyc$ude5ocuk4n$u8fu3p5asn$gdyohe743u"

modelCuidProperty :: String
modelCuidProperty = "model://perspectives.domains#tiodn6tcyc$huw4rt0uj8$External$z58i6r2enz"

------------------------------------------------------------------------------------
-- COUCHDBMANAGEMENT
------------------------------------------------------------------------------------
couchdbManagementModelName :: String
couchdbManagementModelName = "model://perspectives.domains#xyfxpg3lzq" -- CouchdbManagement

versionToInstall :: String
versionToInstall = "model://perspectives.domains#xyfxpg3lzq$purp0vollf$External$elbyhcbqpi"

modelURI :: String
modelURI = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$External$lv7ca4f7ux"

versionedModelURI :: String
versionedModelURI = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$External$hp8fq71nqg"

conversationSources :: String
conversationSources = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$t93c222nct"

conversationSourceDocumentName :: String
conversationSourceDocumentName = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$t93c222nct$qhdqfn7sff"

conversationSourceDocumentKind :: String
conversationSourceDocumentKind = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$t93c222nct$x8hxas4o7w"

conversationSourceContextType :: String
conversationSourceContextType = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$t93c222nct$wfu03odqxe"

conversationSourceYaml :: String
conversationSourceYaml = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$t93c222nct$j3nnom60iw"

conversationSourceLastYamlChangeDT :: String
conversationSourceLastYamlChangeDT = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$t93c222nct$ee6ccgs91b"

modelURIReadable :: String
modelURIReadable = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$External$b8y8q4gqqz"

versionedModelManifestModelCuid :: String
versionedModelManifestModelCuid = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$External$k8068785f1"

versionedModelManifestPublished :: String
versionedModelManifestPublished = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$External$gt6c8qghah"

modelDependency :: String
modelDependency = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$qrou5s8995"

modelDependencyModelId :: String
modelDependencyModelId = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$qrou5s8995$wjue2mrlfd"

modelDependencyDeclaredRequirement :: String
modelDependencyDeclaredRequirement = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$qrou5s8995$mpunl362yp"

modelDependencyResolvedModel :: String
modelDependencyResolvedModel = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$qrou5s8995$wggwazq9a9"

modelDependencyResolvedVersion :: String
modelDependencyResolvedVersion = "model://perspectives.domains#xyfxpg3lzq$j4md0196ew$qrou5s8995$thmfgjfem7"

manifestsRole :: String
manifestsRole = "model://perspectives.domains#xyfxpg3lzq$r6cizdyven$murhlatx75"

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
channelInitiator = "model://perspectives.domains#tiodn6tcyc$evnddhrzdw$e3p1yjfllk"

channel :: String
channel = "model://perspectives.domains#tiodn6tcyc$evnddhrzdw"

channelDatabase :: String
channelDatabase = "model://perspectives.domains#tiodn6tcyc$evnddhrzdw$External$nq0ddmruil"

channelPartner :: String
channelPartner = "model://perspectives.domains#tiodn6tcyc$evnddhrzdw$co68ppsx5m"

------------------------------------------------------------------------------------
-- PHYSICALCONTEXT
------------------------------------------------------------------------------------
addressHost :: String
addressHost = "model://perspectives.domains#tiodn6tcyc$nt9e6zaovz$b0zwl7rvko$fw8jv41clu"

addressPort :: String
addressPort = "model://perspectives.domains#tiodn6tcyc$nt9e6zaovz$b0zwl7rvko$ni50dq6nkc"

addressRelayHost :: String
addressRelayHost = "model://perspectives.domains#tiodn6tcyc$nt9e6zaovz$b0zwl7rvko$qqlmpyn2bb"

addressRelayPort :: String
addressRelayPort = "model://perspectives.domains#tiodn6tcyc$nt9e6zaovz$b0zwl7rvko$xvqqus94vj"

------------------------------------------------------------------------------------
-- BROKERSERVICES
------------------------------------------------------------------------------------
brokerService :: String
brokerService = "model://perspectives.domains#zjuzxbqpgc$ou26ew3npp"

myBrokers :: String
myBrokers = "model://perspectives.domains#zjuzxbqpgc$me48uhv82h$i54ha6wb35"

brokerServiceAccounts :: String
brokerServiceAccounts = "model://perspectives.domains#zjuzxbqpgc$ou26ew3npp$gu1peg7mtj"

brokerServiceContractInUse :: String
brokerServiceContractInUse = "model://perspectives.domains#zjuzxbqpgc$me48uhv82h$dkh9yd3gpt"

brokerEndpoint :: String
brokerEndpoint = "model://perspectives.domains#zjuzxbqpgc$tdr96p2qj0$External$jj9n99rz37"

brokerServiceExchange :: String
brokerServiceExchange = "model://perspectives.domains#zjuzxbqpgc$tdr96p2qj0$External$qz92s62qi8"

brokerContract :: String
brokerContract = "model://perspectives.domains#zjuzxbqpgc$tdr96p2qj0"

accountHolder :: String
accountHolder = "model://perspectives.domains#zjuzxbqpgc$tdr96p2qj0$gpwpevx4e5"

accountHolderName :: String
accountHolderName = "model://perspectives.domains#zjuzxbqpgc$tdr96p2qj0$gpwpevx4e5$r24zt90qck"

accountHolderPassword :: String
accountHolderPassword = "model://perspectives.domains#zjuzxbqpgc$tdr96p2qj0$gpwpevx4e5$vwlg6809lk"

accountHolderQueueName :: String
accountHolderQueueName = "model://perspectives.domains#zjuzxbqpgc$tdr96p2qj0$External$nj59oprdwa"

-- "model:perspectives.domains#Couchdb$ContextInstances"

------------------------------------------------------------------------------------
-- AUTHENTICATION
------------------------------------------------------------------------------------
userWithCredentials :: String
userWithCredentials = "model://perspectives.domains#tiodn6tcyc$pl2u8t8nih"

userWithCredentialsUsername :: String
userWithCredentialsUsername = "model://perspectives.domains#tiodn6tcyc$pl2u8t8nih$ht63onkwto"

userWithCredentialsPassword :: String
userWithCredentialsPassword = "model://perspectives.domains#tiodn6tcyc$pl2u8t8nih$xt48hxu7dy"

userWithCredentialsAuthorizedDomain :: String
userWithCredentialsAuthorizedDomain = "model://perspectives.domains#tiodn6tcyc$pl2u8t8nih$ym5zfr0ghe"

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
mySharedFileServices = "model://perspectives.domains#xjrfkxrzyt$p6irsi0fot$zbhqrtftsu"

actualSharedFileServer :: String
actualSharedFileServer = "model://perspectives.domains#xjrfkxrzyt$p6irsi0fot$ee6lcb9jxh"

fileShareCredentials :: String
fileShareCredentials = "model://perspectives.domains#xjrfkxrzyt$z685qvaro6$r7vvr6u68p"

------------------------------------------------------------------------------------
-- USED IN TESTS
------------------------------------------------------------------------------------
outgoingInvitationsType :: String
outgoingInvitationsType = "model://perspectives.domains#tiodn6tcyc$gu4otpfq9c$mgp2b54oym"

inviterType :: String
inviterType = "model://perspectives.domains#tiodn6tcyc$nkllrx0n2x$h65m7d31n8"

inviteeType :: String
inviteeType = "model://perspectives.domains#tiodn6tcyc$nkllrx0n2x$qzucadvv8p"

invitationGuestType :: String
invitationGuestType = "model://perspectives.domains#tiodn6tcyc$nkllrx0n2x$mt9x7durns"

invitationMessageProp :: String
invitationMessageProp = "model://perspectives.domains#tiodn6tcyc$nkllrx0n2x$External$rr9p8rvjp8"

serialisedInvitationProp :: String
serialisedInvitationProp = "model://perspectives.domains#tiodn6tcyc$nkllrx0n2x$External$t8txixzv0y"

------------------------------------------------------------------------------------
-- HELPPROJECT
------------------------------------------------------------------------------------
helpProject :: String
helpProject = "model://perspectives.domains#siqjgdxh28$d5od2wfzb1"

helpProjectModel :: String
helpProjectModel = "model://perspectives.domains#siqjgdxh28$d5od2wfzb1$pxyando20i"

conversationBranches :: String
conversationBranches = "model://perspectives.domains#siqjgdxh28$d5od2wfzb1$n1aurnot6t"

conversationText :: String
conversationText = "model://perspectives.domains#siqjgdxh28$lssfjn8xok$External$x9c758uu9l"

conversationBranchecontextType :: String
conversationBranchecontextType = "model://perspectives.domains#siqjgdxh28$lssfjn8xok$External$muafe4rs03"

conversationBranchIdentifier :: String
conversationBranchIdentifier = "model://perspectives.domains#siqjgdxh28$lssfjn8xok$External$dchiw5pxy1"
