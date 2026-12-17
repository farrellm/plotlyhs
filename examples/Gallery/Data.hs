{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The data sets the examples draw.
module Gallery.Data
  ( Tip (..),
    tips,
    billC,
    tipC,
    sexC,
    smokerC,
    dayC,
    sizeC,
    Price (..),
    prices,
    City (..),
    cities,
    Country (..),
    countries,
    Stage (..),
    stages,
    Task (..),
    tasks,
    Mix (..),
    mixes,
    regions,
    regionShapes,
  )
where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import Data.Time (LocalTime (..), fromGregorian, midnight)
import Graphics.Plotly.Express (Column, column)

-- | Restaurant bills: part of the tips data set plotly.py's examples use.
data Tip = Tip {bill :: Double, tip :: Double, sex :: Text, smoker :: Text, day :: Text, size :: Int}

tips :: [Tip]
tips =
  [ Tip 16.99 1.01 "Female" "No" "Sun" 2,
    Tip 10.34 1.66 "Male" "No" "Sun" 3,
    Tip 21.01 3.50 "Male" "No" "Sun" 3,
    Tip 23.68 3.31 "Male" "No" "Sun" 2,
    Tip 24.59 3.61 "Female" "No" "Sun" 4,
    Tip 25.29 4.71 "Male" "No" "Sun" 4,
    Tip 8.77 2.00 "Male" "No" "Sun" 2,
    Tip 26.88 3.12 "Male" "No" "Sun" 4,
    Tip 15.04 1.96 "Male" "No" "Sun" 2,
    Tip 14.78 3.23 "Male" "No" "Sun" 2,
    Tip 10.27 1.71 "Male" "No" "Sun" 2,
    Tip 35.26 5.00 "Female" "No" "Sun" 4,
    Tip 15.42 1.57 "Male" "No" "Sun" 2,
    Tip 18.43 3.00 "Male" "No" "Sun" 4,
    Tip 14.83 3.02 "Female" "No" "Sun" 2,
    Tip 21.58 3.92 "Male" "No" "Sun" 2,
    Tip 10.33 1.67 "Female" "No" "Sun" 3,
    Tip 16.29 3.71 "Male" "No" "Sun" 3,
    Tip 16.97 3.50 "Female" "No" "Sun" 3,
    Tip 20.65 3.35 "Male" "No" "Sat" 3,
    Tip 17.92 4.08 "Male" "No" "Sat" 2,
    Tip 20.29 2.75 "Female" "No" "Sat" 2,
    Tip 15.77 2.23 "Female" "No" "Sat" 2,
    Tip 39.42 7.58 "Male" "No" "Sat" 4,
    Tip 19.82 3.18 "Male" "No" "Sat" 2,
    Tip 17.81 2.34 "Male" "No" "Sat" 4,
    Tip 13.37 2.00 "Male" "No" "Sat" 2,
    Tip 12.69 2.00 "Male" "No" "Sat" 2,
    Tip 21.70 4.30 "Male" "No" "Sat" 2,
    Tip 19.65 3.00 "Female" "No" "Sat" 2,
    Tip 9.55 1.45 "Male" "No" "Sat" 2,
    Tip 18.35 2.50 "Male" "No" "Sat" 4,
    Tip 15.06 3.00 "Female" "No" "Sat" 2,
    Tip 20.69 2.45 "Female" "No" "Sat" 4,
    Tip 17.78 3.27 "Male" "No" "Sat" 2,
    Tip 24.06 3.60 "Male" "No" "Sat" 3,
    Tip 16.31 2.00 "Male" "No" "Sat" 3,
    Tip 16.93 3.07 "Female" "No" "Sat" 3,
    Tip 18.69 2.31 "Male" "No" "Sat" 3,
    Tip 31.27 5.00 "Male" "No" "Sat" 3,
    Tip 16.04 2.24 "Male" "No" "Sat" 3,
    Tip 38.01 3.00 "Male" "Yes" "Sat" 4,
    Tip 26.41 1.50 "Female" "No" "Sat" 2,
    Tip 11.24 1.76 "Male" "Yes" "Sat" 2,
    Tip 48.27 6.73 "Male" "No" "Sat" 4,
    Tip 20.29 3.21 "Male" "Yes" "Sat" 2,
    Tip 13.81 2.00 "Male" "Yes" "Sat" 2,
    Tip 11.02 1.98 "Male" "Yes" "Sat" 2,
    Tip 18.29 3.76 "Male" "Yes" "Sat" 4,
    Tip 17.59 2.64 "Male" "No" "Sat" 3,
    Tip 27.20 4.00 "Male" "No" "Thur" 4,
    Tip 22.76 3.00 "Male" "No" "Thur" 2,
    Tip 17.29 2.71 "Male" "No" "Thur" 2,
    Tip 19.44 3.00 "Male" "Yes" "Thur" 2,
    Tip 16.66 3.40 "Male" "No" "Thur" 2,
    Tip 10.07 1.83 "Female" "No" "Thur" 1,
    Tip 32.68 5.00 "Male" "Yes" "Thur" 2,
    Tip 15.98 2.03 "Male" "No" "Thur" 2,
    Tip 34.83 5.17 "Female" "No" "Thur" 4,
    Tip 13.03 2.00 "Male" "No" "Thur" 2,
    Tip 18.28 4.00 "Male" "No" "Thur" 2,
    Tip 24.71 5.85 "Male" "No" "Thur" 2,
    Tip 21.16 3.00 "Male" "No" "Thur" 2,
    Tip 28.97 3.00 "Male" "Yes" "Fri" 2,
    Tip 22.49 3.50 "Male" "No" "Fri" 2,
    Tip 5.75 1.00 "Female" "Yes" "Fri" 2,
    Tip 16.32 4.30 "Female" "Yes" "Fri" 2,
    Tip 22.75 3.25 "Female" "No" "Fri" 2,
    Tip 40.17 4.73 "Male" "Yes" "Fri" 4,
    Tip 27.28 4.00 "Male" "Yes" "Fri" 2,
    Tip 12.03 1.50 "Male" "Yes" "Fri" 2,
    Tip 21.01 3.00 "Male" "Yes" "Fri" 2,
    Tip 12.46 1.50 "Male" "No" "Fri" 2,
    Tip 11.35 2.50 "Female" "Yes" "Fri" 2,
    Tip 15.38 3.00 "Female" "Yes" "Fri" 2
  ]

billC, tipC, sexC, smokerC, dayC, sizeC :: Column Tip
billC = column "total_bill" (.bill)
tipC = column "tip" (.tip)
sexC = column "sex" (.sex)
smokerC = column "smoker" (.smoker)
dayC = column "day" (.day)
sizeC = column "size" (.size)

-- | Two share prices by date, in wide form.
data Price = Price {date :: Text, alpha :: Double, beta :: Double}

prices :: [Price]
prices =
  [ Price "2024-01-01" 100 100,
    Price "2024-02-01" 104 98,
    Price "2024-03-01" 103 101,
    Price "2024-04-01" 109 97,
    Price "2024-05-01" 112 103,
    Price "2024-06-01" 108 108,
    Price "2024-07-01" 115 106,
    Price "2024-08-01" 121 111
  ]

-- | Cities, with their populations in millions.
data City = City {name :: Text, lat :: Double, lon :: Double, population :: Double, country :: Text}

cities :: [City]
cities =
  [ City "Montreal" 45.50 (-73.57) 1.8 "Canada",
    City "Toronto" 43.65 (-79.38) 2.8 "Canada",
    City "Vancouver" 49.28 (-123.12) 0.7 "Canada",
    City "Calgary" 51.05 (-114.07) 1.3 "Canada",
    City "New York" 40.71 (-74.01) 8.3 "United States",
    City "Chicago" 41.88 (-87.63) 2.7 "United States",
    City "Denver" 39.74 (-104.99) 0.7 "United States",
    City "Los Angeles" 34.05 (-118.24) 3.9 "United States",
    City "Seattle" 47.61 (-122.33) 0.7 "United States",
    City "Mexico City" 19.43 (-99.13) 9.2 "Mexico",
    City "Monterrey" 25.69 (-100.32) 1.1 "Mexico"
  ]

-- | Countries, by ISO 3166 code.
data Country = Country {iso :: Text, continent :: Text, lifeExp :: Double}

countries :: [Country]
countries =
  [ Country "CAN" "Americas" 82.3,
    Country "USA" "Americas" 78.5,
    Country "MEX" "Americas" 75.0,
    Country "BRA" "Americas" 75.9,
    Country "ARG" "Americas" 76.6,
    Country "GBR" "Europe" 81.3,
    Country "FRA" "Europe" 82.7,
    Country "DEU" "Europe" 81.0,
    Country "ESP" "Europe" 83.3,
    Country "CHN" "Asia" 78.2,
    Country "IND" "Asia" 70.8,
    Country "JPN" "Asia" 84.5,
    Country "AUS" "Oceania" 83.1,
    Country "NGA" "Africa" 53.6,
    Country "ZAF" "Africa" 62.3
  ]

-- | Visitors reaching each stage of a sale, by office.
data Stage = Stage {stage :: Text, office :: Text, visitors :: Int}

stages :: [Stage]
stages =
  [ Stage stage' office' n
  | (office', counts) <- [("Montreal", [120, 60, 30, 12]), ("Toronto", [150, 90, 35, 20])],
    (stage', n) <- zip ["Visit", "Sign-up", "Trial", "Purchase"] counts
  ]

-- | A project's tasks.
data Task = Task {task :: Text, start :: LocalTime, finish :: LocalTime, team :: Text}

tasks :: [Task]
tasks =
  [ Task "Design" (on 2024 1 1) (on 2024 1 20) "Product",
    Task "Build" (on 2024 1 15) (on 2024 3 10) "Engineering",
    Task "Test" (on 2024 3 1) (on 2024 3 31) "Engineering",
    Task "Launch" (on 2024 4 1) (on 2024 4 10) "Product"
  ]
  where
    on y m d = LocalTime (fromGregorian y m d) midnight

-- | Mixtures of three parts.
data Mix = Mix {sand :: Double, silt :: Double, clay :: Double, soil :: Text}

mixes :: [Mix]
mixes =
  [ Mix 0.70 0.20 0.10 "sandy",
    Mix 0.60 0.25 0.15 "sandy",
    Mix 0.20 0.60 0.20 "silty",
    Mix 0.15 0.70 0.15 "silty",
    Mix 0.20 0.25 0.55 "clay",
    Mix 0.10 0.30 0.60 "clay",
    Mix 0.40 0.40 0.20 "loam"
  ]

-- | Values of three square regions in 'regionShapes'.
regions :: [(Text, Double)]
regions = [("north", 3), ("south", 7), ("east", 5)]

-- | GeoJSON for 'regions': three squares around the Mediterranean.
regionShapes :: Value
regionShapes =
  object
    [ "type" .= ("FeatureCollection" :: Text),
      "features" .= [feature "north" 10 40, feature "south" 10 30, feature "east" 20 35]
    ]
  where
    feature :: Text -> Double -> Double -> Value
    feature fid lon0 lat0 =
      object
        [ "type" .= ("Feature" :: Text),
          "id" .= fid,
          "properties" .= object ["name" .= fid],
          "geometry"
            .= object
              [ "type" .= ("Polygon" :: Text),
                "coordinates" .= [[[lon0 - 4, lat0 - 4], [lon0 + 4, lat0 - 4], [lon0 + 4, lat0 + 4], [lon0 - 4, lat0 + 4], [lon0 - 4, lat0 - 4 :: Double]]]
              ]
        ]
