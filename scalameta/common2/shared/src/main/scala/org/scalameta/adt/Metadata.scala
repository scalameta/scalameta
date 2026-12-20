package org.scalameta.adt

import scala.meta.internal.trees.FieldAnnotations.*

import scala.annotation.StaticAnnotation
import scala.reflect.classTag

object Metadata {

  trait Adt
  class root extends StaticAnnotation
  class branch extends StaticAnnotation
  class leafClass extends StaticAnnotation
  class leafCompanion extends StaticAnnotation
  class noneClass extends StaticAnnotation
  class byNeedField extends StaticAnnotation
  class privateField extends StaticAnnotation

  private[adt] val precedesClassTag = classTag[precedes]
  private[adt] val interlacesClassTag = classTag[interlaces]

}
