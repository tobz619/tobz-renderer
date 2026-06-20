module Entity.Common where
import Geomancy.Mat4

class ComposeTransform a where
  getTransform :: a -> a
  compose :: a -> a -> a

instance ComposeTransform (Mat4) where
  getTransform = id
  compose f g = f `matrixProduct` g

(!*!) :: Mat4 -> Mat4 -> Mat4
(!*!) = matrixProduct