addSbtPlugin("ch.epfl.scala"      % "sbt-scalafix"             % "0.14.10")
addSbtPlugin("com.earldouglas"    % "xsbt-web-plugin"          % "4.2.5")
addSbtPlugin("com.timushev.sbt"   % "sbt-updates"              % "0.7.1")
addSbtPlugin("com.github.sbt"     % "sbt-git"                  % "2.2.0")
addSbtPlugin("com.typesafe.sbt"   % "sbt-native-packager"      % "1.8.1")
addSbtPlugin("org.portable-scala" % "sbt-scalajs-crossproject" % "1.4.0")
addSbtPlugin("org.scala-js"       % "sbt-jsdependencies"       % "1.0.2")
addSbtPlugin("org.scala-js"       % "sbt-scalajs"              % "1.23.0")
addSbtPlugin("com.github.sbt" % "sbt-jmh"                  % "0.4.9")
addSbtPlugin("se.marcuslonnberg"  % "sbt-docker"               % "1.11.0")

libraryDependencies += "org.scala-js" %% "scalajs-env-jsdom-nodejs" % "1.1.1"
