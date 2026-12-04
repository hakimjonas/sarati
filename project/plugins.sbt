// sbt-ghoula is published to GitHub Packages, which requires a read:packages token.
resolvers += "GitHub Packages sbt-ghoula" at "https://maven.pkg.github.com/hakimjonas/sbt-ghoula"

credentials ++= ghoulaCredentials

lazy val ghoulaCredentials: Seq[Credentials] =
  sys.env.get("GITHUB_TOKEN") match {
    case Some(token) =>
      Seq(Credentials("GitHub Package Registry", "maven.pkg.github.com", "hakimjonas", token))
    case None =>
      val file = Path.userHome / ".sbt" / "credentials"
      if (file.isFile) Seq(Credentials(file)) else Seq.empty
  }

// Shared compiler options, scalafmt and scalafix configuration.
addSbtPlugin("net.ghoula" % "sbt-ghoula" % "0.1.2")
addSbtPlugin("com.github.sbt" % "sbt-dynver" % "5.2.0")

// Signing for Maven Central (`publishSigned`).
addSbtPlugin("com.github.sbt" % "sbt-pgp" % "2.4.0")

// Coverage
addSbtPlugin("org.scoverage" % "sbt-scoverage" % "2.4.4")

// Benchmarking
// project/plugins.sbt
addSbtPlugin("com.github.sbt" % "sbt-jmh" % "0.4.9")
addSbtPlugin("com.eed3si9n" % "sbt-assembly" % "2.5.0")
