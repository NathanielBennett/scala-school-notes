val l = List(
    "--out",
    "datatech-platform-prod.staging.braze_consents"
)

l.headOption.exists{ s => s.endsWith("out") }