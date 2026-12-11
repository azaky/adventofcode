// Only here so the editor (kotlin-lsp) can resolve the Kotlin stdlib.
// Solutions are still compiled and run with ./ktcc.
plugins {
    kotlin("jvm") version "2.4.21" // keep in sync with `kotlinc -version`
}

repositories {
    mavenCentral()
}

sourceSets {
    main {
        kotlin.srcDir(".")
        kotlin.include("*.kt")
    }
}
