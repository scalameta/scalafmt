package org.scalafmt.config

import scala.reflect.ClassTag

private[config] object ReflectOps {

  implicit class ImplicitAnyRef[T <: AnyRef](val target: T) extends AnyVal {
    def invokeAs[R](methodName: String, args: (Class[?], AnyRef)*): R =
      invoke(methodName, args*).asInstanceOf[R]

    def invoke(methodName: String, args: (Class[?], AnyRef)*): AnyRef = target
      .getClass.invokeStaticOn(target, methodName, args*)
  }

  implicit class ImplicitAny[T](val target: T) extends AnyVal {
    def asParam(implicit classTag: ClassTag[T]): (Class[?], AnyRef) =
      asParam(classTag.runtimeClass)

    def asParam(clazz: Class[?]): (Class[?], AnyRef) =
      (clazz, target.asInstanceOf[AnyRef])
  }

  implicit class ImplicitClass(val clazz: Class[?]) extends AnyVal {
    def invokeStaticAs[T](methodName: String, args: (Class[?], AnyRef)*): T =
      invokeStatic(methodName, args*).asInstanceOf[T]

    def invokeStatic(methodName: String, args: (Class[?], AnyRef)*): AnyRef =
      invokeStaticOn(null, methodName, args*)

    def invokeStaticOn(
        target: AnyRef,
        methodName: String,
        args: (Class[?], AnyRef)*,
    ): AnyRef = {
      val method = clazz.getMethod(methodName, args.map(_._1)*)
      method.invoke(target, args.map(_._2)*)
    }
  }

}
