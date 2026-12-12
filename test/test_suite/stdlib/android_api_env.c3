// #target: android-aarch64
// #opt: --android-api
// #opt: 24
module test;

$assert env::ANDROID_API == 24;

fn void main() {}
