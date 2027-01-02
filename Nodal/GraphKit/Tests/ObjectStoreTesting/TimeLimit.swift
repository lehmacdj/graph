import Testing

extension TimeLimitTrait.Duration {
    /// Ends only a test that hangs. A healthy one can take many minutes while other programs flush the
    /// same disk: each flush blocks one of the few threads that all tests share.
    public static var forHangs: Self { .minutes(30) }
}
