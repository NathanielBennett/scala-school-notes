
import java.io.File
import java.nio.file.Paths
val v = Paths.get("test/").toAbsolutePath

val f = v.toFile

val ex = f.exists()
val dir = f.isDirectory

