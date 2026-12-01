package scala.meta

// TODO: drop the parents and the self type with the deprecated implicits
private[meta] trait VersionSpecificApis
    extends classifiers.DeprecatedApi
    with parsers.DeprecatedApi
    with prettyprinters.DeprecatedApi
    with tokenizers.DeprecatedApi
    with transversers.DeprecatedApi {
  this: classifiers.Api with parsers.Api with prettyprinters.Api with transversers.Api =>
}
