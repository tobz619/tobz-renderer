module Entity.Line where

import Debug.Trace qualified as Debug
import Entity.Point
import Data.DList
import qualified Data.DList as DL
import Entity.Mesh.Common
import Materials.Properties.Generic.Types
import Renderer.Common

data Line = Line {start :: ScreenPoint, end :: ScreenPoint}

-- mkLineCoords :: Int -> Int -> Float -> Int -> Int -> Float -> Maybe VertexColour -> DList FragmentInfo
-- mkLineCoords ax' ay' az' bx' by' bz' mcol = go ax' ay' az' bx' by' bz' mcol False
--   where
--     go ax ay az bx by bz col transposed
--       | abs (ax - bx) < abs (ay - by) = go ay ax az by bx bz col True
--       | ax > bx = go bx by bz ax ay az col transposed
--       | otherwise =
--           DL.unfoldr
--             ( \x ->
--                 if x <= bx
--                   then
--                     let t = (fromIntegral $ x - ax) / (fromIntegral $ bx - ax) :: Float
--                         y = (round (fromIntegral ay + t * (fromIntegral $ by - ay)))
--                         z = az + t*( bz - az)
--                      in Just
--                           (if transposed then FragmentInfo (V2 y x) z col else FragmentInfo (V2 x y) z col, x + 1)
--                   else Nothing
--             )
--             ax