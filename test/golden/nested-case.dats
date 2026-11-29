fun isolated(pf: !Ingress | mode: Session): bool = case+ mode of
  | SessionNormal() => false
  | SessionSelfTest() => (case+ ingress_env(pf | "CONFIG_DIR") of
    | ~EnvSet(_) => false | ~EnvEmpty() => true | ~EnvUnset() => true)
fun run(mode: RunMode): void = case+ mode of ~RunDump(path) => dump(path) | ~RunTest() => let val () = prepare() in test() end
val selftest = (case+ mode of SessionSelfTest() => true | SessionNormal() => false): bool
