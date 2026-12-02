package ammonite.unit

import ammonite.runtime.{SpecialClassLoader, Storage}
import ammonite.util.{Imports, Tag}
import utest._

object StorageTests extends TestSuite {

  override def tests = Tests {
    println("StorageTests")

    test("classFileHash") {
      def hash(bytes: Array[Byte]) = {
        val cl = new SpecialClassLoader(getClass.getClassLoader, Nil, Set.empty)
        cl.addClassFile("Foo", bytes)
        cl.classpathHash(None).toSeq
      }
      // same sum of bytes, different byte code
      assert(hash(Array[Byte](1, 2)) != hash(Array[Byte](2, 1)))
      assert(hash(Array[Byte](1, 2)) == hash(Array[Byte](1, 2)))
    }

    test("dependencyRoundTrip") {
      import Storage.depRW
      val deps = Seq(
        coursierapi.Dependency.of("org", "name", "1.0"),
        coursierapi.Dependency.of("org", "name", "1.0")
          .withPublication(new coursierapi.Publication("name", "zip", "zip", "dist")),
        coursierapi.Dependency.of("org", "name", "1.0")
          .withClassifier("sources")
          .withTransitive(false)
          .addExclusion("excluded", "module")
      )
      for (dep <- deps) {
        val json = upickle.default.write(dep)
        val readBack = upickle.default.read[coursierapi.Dependency](json)
        assert(readBack == dep)
      }
    }

    test("compileCache") {
      val dir = os.temp.dir(prefix = "amm-storage-tests")
      try {
        val storage = new Storage.Folder(dir)
        val tag = Tag("code", "env", "whitelist")
        val classFiles = Vector(
          "foo/Foo.class" -> Array[Byte](1, 2, 3),
          "foo/Foo.tasty" -> Array[Byte](4, 5)
        )
        storage.compileCacheSave("foo.Foo", tag, Storage.CompileCache(classFiles, Imports()))
        val loaded = storage.compileCacheLoad("foo.Foo", tag)
          .getOrElse(sys.error("Cache not found"))
        // the metadata file of the cache isn't a class file
        val loadedClassFiles = loaded.classFiles.map { case (n, b) => (n, b.toSeq) }.sortBy(_._1)
        val expected = classFiles.map { case (n, b) => (n, b.toSeq) }
        assert(loadedClassFiles == expected)
        // no temporary files left
        val leftovers = os.walk(dir).filter(_.last.contains("amm-tmp"))
        assert(leftovers.isEmpty)
      } finally os.remove.all(dir)
    }
  }
}
