{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}

module Entity.Mesh.Format.Obj.Obj where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Vector.Strict qualified as V
import Entity.Mesh.Common
import Entity.Mesh.Mesh
import Geomancy.Vec3
import Entity.Mesh.Format.Obj.Types

meshOctahedron :: Mesh
meshOctahedron = BaseMesh $ toMeshInfo objOctahedron

objOctahedron :: ObjFile
objOctahedron =
  ObjFile
    { objFilename = "octahedron",
      objTransform = noTransform,
      objAlbedoTextureFile = Nothing,
      objNormalTextureFile = Nothing,
      objSpecularTextureFile = Nothing,
      objVertices =
        V.fromList
          [ Vertex (vec3 1 0 0) (colourList V.!? 1) (Just $ vec3 (1) 0 0) Nothing,
            Vertex (vec3 0 1 0) (colourList V.!? 2) (Just $ vec3 0 (1) 0) Nothing,
            Vertex (vec3 0 0 1) (colourList V.!? 3) (Just $ vec3 0 0 (1)) Nothing,
            Vertex (vec3 (-1) 0 0) (colourList V.!? 0) (Just $ vec3 (-1) 0 0) Nothing,
            Vertex (vec3 0 (-1) 0) (colourList V.!? 0) (Just $ vec3 0 (-1) 0) Nothing,
            Vertex (vec3 0 0 (-1)) (colourList V.!? 0) (Just $ vec3 0 0 (-1)) Nothing
          ],
      objFaces = faceMap,
      objNormals = V.empty,
      objTextures = V.empty,
      objSmoothState = 0
    }
  where
    faceMap =
      Map.singleton
        T.empty
        ( 0,
          V.fromList -- Remember to declare vertices in counter clockwise winding order.
            [ Tri (ObjFaceVertInformation 1 Nothing Nothing) (ObjFaceVertInformation 3 Nothing Nothing) (ObjFaceVertInformation 2 Nothing Nothing),
              Tri (ObjFaceVertInformation 1 Nothing Nothing) (ObjFaceVertInformation 2 Nothing Nothing) (ObjFaceVertInformation 6 Nothing Nothing),
              Tri (ObjFaceVertInformation 1 Nothing Nothing) (ObjFaceVertInformation 6 Nothing Nothing) (ObjFaceVertInformation 5 Nothing Nothing),
              Tri (ObjFaceVertInformation 1 Nothing Nothing) (ObjFaceVertInformation 5 Nothing Nothing) (ObjFaceVertInformation 3 Nothing Nothing),
              Tri (ObjFaceVertInformation 4 Nothing Nothing) (ObjFaceVertInformation 5 Nothing Nothing) (ObjFaceVertInformation 6 Nothing Nothing),
              Tri (ObjFaceVertInformation 4 Nothing Nothing) (ObjFaceVertInformation 2 Nothing Nothing) (ObjFaceVertInformation 3 Nothing Nothing),
              Tri (ObjFaceVertInformation 4 Nothing Nothing) (ObjFaceVertInformation 3 Nothing Nothing) (ObjFaceVertInformation 5 Nothing Nothing),
              Tri (ObjFaceVertInformation 4 Nothing Nothing) (ObjFaceVertInformation 6 Nothing Nothing) (ObjFaceVertInformation 2 Nothing Nothing)
            ]
        )

