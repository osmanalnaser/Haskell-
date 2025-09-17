

data Player = Player Name Team Shirt Foot Position deriving Show 

type Name = String 
type Team = String
type Shirt = Int
data Foot = LeftF | RightF deriving (Show, Eq)
data Position = Goalkeeper | Defender | Midfielder | Forward deriving (Show, Eq)

messi = Player "Messi" "Miami" 10 LeftF Forward 
cristiano = Player "Cristiano" "Alnasr" 7 RightF Forward 
neymar = Player "Neymar" "Alnasr" 7 RightF Midfielder 


team :: Player -> Team
team (Player _ t _ _ _) = t 

sameTeam :: [Player] -> Bool 
sameTeam [] = True 
sameTeam (p1:p2:ps) = team p1 == team p2 && sameTeam ps

list1 = [messi, cristiano, neymar]
list2 = [cristiano, neymar]

number :: Player -> Shirt  
number (Player _ _ n _ _) = n


uniqueNumbers :: [Player] -> Bool 
uniqueNumbers [] = True 
uniqueNumbers (p:ps) = availableNumber (number p) ps && uniqueNumbers ps 
                where  availableNumber n []     = True 
                       availableNumber n (p:ps) = n /= number p && availableNumber n ps


position :: Player -> Position 
position (Player _ _ _ _ p) = p

coverPositions :: [Player] -> Bool 
coverPositions ps = isCovered Goalkeeper ps && 
                    isCovered Defender   ps &&
                    isCovered Midfielder ps &&
                    isCovered Forward    ps 
        where       isCovered pos []     = False 
                    isCovered pos (p:ps) = pos == position p || isCovered pos ps

data Astronaut = Astronaut { benutzername  :: Benutzer 
                             ,rolle        :: Rolle 
                             ,zustand      :: Zustand 
                             ,aufgaben     :: [Aufgaben]
                             ,farbe        :: Farbe 
                             }
type Benutzer = String 
type Aufgaben = String
data Rolle    = Crewmate | Imposter             deriving (Show, Read, Eq)
data Zustand  = Tot | Lebendig                  deriving (Show, Read, Eq)
data Farbe    = Blau | Rot | Lila | Gelb | Rosa deriving (Show, Read, Eq, Enum)


instance Show Astronaut where 
    show a = benutzername a ++ ":" ++ show (farbe a)

instance Eq Astronaut where 
    a1 == a2 = benutzername a1 == benutzername a2 && farbe a1 == farbe a2

isCrewmate :: Astronaut -> Bool 
isCrewmate a = rolle a == Crewmate 

osman = Astronaut {benutzername = "Osman", rolle = Crewmate, zustand = Lebendig, aufgaben = [], farbe = Rot}



