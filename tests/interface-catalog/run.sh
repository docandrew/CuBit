#!/usr/bin/env bash
set -euo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT="$(cd "$DIR/../.." && pwd)"
LINKS="$DIR/build/links"

mkdir -p "$LINKS"
ln -sf "$ROOT/userspace/runtime/gnat/cubit.ads" "$LINKS/"
ln -sf "$ROOT/userspace/runtime/gnat/cubit-interface_declarations.ads" "$LINKS/"
ln -sf "$ROOT/userspace/runtime/gnat/cubit-interface_declarations.adb" "$LINKS/"
ln -sf "$ROOT/userspace/services/procmgr/interface_catalog.ads" "$LINKS/"
ln -sf "$ROOT/userspace/services/procmgr/interface_catalog.adb" "$LINKS/"
ln -sf "$ROOT/userspace/services/procmgr/activation_table.ads" "$LINKS/"
ln -sf "$ROOT/userspace/services/procmgr/activation_table.adb" "$LINKS/"

echo "=== [1/3] SPARK proof (gnatprove --level=2) on Interface_Declarations, Interface_Catalog & Activation_Table ==="
gnatprove -P "$DIR/prove.gpr" --output=brief

echo "=== [2/3] Hosted Ada tests for Interface_Declarations & Interface_Catalog ==="
gprbuild -q -P "$DIR/tests.gpr"
"$DIR/build/interface_catalog_tests"

echo "=== [3/3] ccl-manifest compiler end-to-end interface offers & requests tests ==="
gprbuild -q -P "$ROOT/userspace/ccl/ccl_manifest.gpr"
MANIFEST_BIN="$ROOT/userspace/ccl/build/manifest/ccl-manifest"
CATALOG="$ROOT/userspace/ccl/catalogs/native-runtime-services.ccl"
TMPDIR_TEST="$(mktemp -d)"
trap 'rm -rf "$TMPDIR_TEST"' EXIT

cat > "$TMPDIR_TEST/weather.ccl" <<'EOF'
(Executable_Manifest
  identity => "com.cubit-os.weather-test"
  version => "0.1.0"
  app => (App_Declaration.Declared
           (App_Presentation
             name => "Weather"
             provides => [
               (Interface_Offer
                 interface => "com.cubit-os.weather.forecast@1"
                 activation => (Activation_Mode.On_Demand 60)
                 purity => Purity_Class.Read_Only_Feed
                 ram_ceiling_mb => 24
                 max_clients => 8)]))
  requests => [
    (service "logstore" "logstore")
    (service "desktop" "desktop")]
  optional => ["desktop"])
EOF

"$MANIFEST_BIN" "$CATALOG" "$TMPDIR_TEST/weather.ccl" \
  --output "$TMPDIR_TEST/weather.S" \
  --startup-output "$TMPDIR_TEST/weather_startup.ads"
grep -q '\.cubit\.interfaces' "$TMPDIR_TEST/weather.S"
echo "  [PASS] ccl-manifest compiles dual-mode App_Presentation provides and emits .cubit.interfaces"

cat > "$TMPDIR_TEST/headless_worker.ccl" <<'EOF'
(Executable_Manifest
  identity => "com.cubit-os.pdf-worker-test"
  version => "0.1.0"
  app => (App_Declaration.Headless [
           (Interface_Offer
             interface => "com.cubit-os.pdf.render@1"
             activation => Activation_Mode.Per_Caller
             purity => Purity_Class.Pure_Worker
             ram_ceiling_mb => 48
             max_clients => 1)])
  requests => [
    (service "logstore" "logstore")])
EOF

"$MANIFEST_BIN" "$CATALOG" "$TMPDIR_TEST/headless_worker.ccl" \
  --output "$TMPDIR_TEST/headless_worker.S"
grep -q '\.cubit\.interfaces' "$TMPDIR_TEST/headless_worker.S"
echo "  [PASS] ccl-manifest compiles Headless_Provider Per_Caller worker and emits .cubit.interfaces"

cat > "$TMPDIR_TEST/calendar.ccl" <<'EOF'
(Executable_Manifest
  identity => "com.cubit-os.calendar-test"
  version => "0.1.0"
  requests => [
    (service "logstore" "logstore")
    (Request.Service
      (Service_Request
        service => "com.cubit-os.weather.forecast@1"
        binding => "weather"
        tier => Role_Tier.Interface))]
  optional => ["weather"])
EOF

"$MANIFEST_BIN" "$CATALOG" "$TMPDIR_TEST/calendar.ccl" \
  --output "$TMPDIR_TEST/calendar.S" \
  --startup-output "$TMPDIR_TEST/calendar_startup.ads"
grep -q '\.cubit\.interfaces' "$TMPDIR_TEST/calendar.S"
grep -q 'function Weather' "$TMPDIR_TEST/calendar_startup.ads"
echo "  [PASS] ccl-manifest compiles optional interface request and generates Startup.Weather"

cat > "$TMPDIR_TEST/self_loop.ccl" <<'EOF'
(Executable_Manifest
  identity => "com.cubit-os.self-loop"
  version => "0.1.0"
  app => (App_Declaration.Headless [
           (Interface_Offer
             interface => "com.cubit-os.loop@1"
             activation => (Activation_Mode.On_Demand 60)
             purity => Purity_Class.Pure_Worker)])
  requests => [
    (Request.Service
      (Service_Request
        service => "com.cubit-os.loop@1"
        binding => "loop"
        tier => Role_Tier.Interface))])
EOF

if "$MANIFEST_BIN" "$CATALOG" "$TMPDIR_TEST/self_loop.ccl" --output "$TMPDIR_TEST/self.S" 2>/dev/null; then
  echo "  [FAIL] ccl-manifest should have rejected direct self-dependency" >&2
  exit 1
fi
echo "  [PASS] ccl-manifest rejects direct self-dependency"

cat > "$TMPDIR_TEST/bad_per_caller.ccl" <<'EOF'
(Executable_Manifest
  identity => "com.cubit-os.bad-worker"
  version => "0.1.0"
  app => (App_Declaration.Headless [
           (Interface_Offer
             interface => "com.cubit-os.pdf@1"
             activation => Activation_Mode.Per_Caller
             purity => Purity_Class.Pure_Worker
             max_clients => 4)]))
EOF

if "$MANIFEST_BIN" "$CATALOG" "$TMPDIR_TEST/bad_per_caller.ccl" --output "$TMPDIR_TEST/bad.S" 2>/dev/null; then
  echo "  [FAIL] ccl-manifest should have rejected Per_Caller max_clients=4" >&2
  exit 1
fi
echo "  [PASS] ccl-manifest rejects Per_Caller with max_clients > 1"

cat > "$TMPDIR_TEST/model_fn_ok.ccl" <<'EOF'
(Executable_Manifest
  identity => "com.cubit-os.ml.spam-cosine"
  version => "0.1.0"
  app => (App_Declaration.Model_Function [
           (Model_Function_Offer
             signature => "com.cubit-os.ml.email-spam@1"
             activation => Activation_Mode.Per_Caller
             ram_ceiling_mb => 24
             max_clients => 1)])
  requests => [
    (service "logstore" "logstore")
    (service "process-manager" "procmgr")]
  optional => ["procmgr"])
EOF

"$MANIFEST_BIN" "$CATALOG" "$TMPDIR_TEST/model_fn_ok.ccl" \
  --output "$TMPDIR_TEST/model_fn_ok.S"
grep -q '\.cubit\.interfaces' "$TMPDIR_TEST/model_fn_ok.S"
echo "  [PASS] ccl-manifest compiles Tier 1 Model_Function onto Pure_Worker .cubit.interfaces"

cat > "$TMPDIR_TEST/model_fn_impure.ccl" <<'EOF'
(Executable_Manifest
  identity => "com.cubit-os.ml.impure-spam"
  version => "0.1.0"
  app => (App_Declaration.Model_Function [
           (Model_Function_Offer
             signature => "com.cubit-os.ml.email-spam@1"
             activation => Activation_Mode.Per_Caller
             ram_ceiling_mb => 24
             max_clients => 1)])
  requests => [
    (service "logstore" "logstore")
    (service "filesystem" "filesystem")])
EOF

if "$MANIFEST_BIN" "$CATALOG" "$TMPDIR_TEST/model_fn_impure.ccl" --output "$TMPDIR_TEST/impure.S" 2>/dev/null; then
  echo "  [FAIL] ccl-manifest should have rejected Model_Function requesting filesystem" >&2
  exit 1
fi
echo "  [PASS] ccl-manifest rejects impure Tier 1 Model_Function requesting filesystem"

cat > "$TMPDIR_TEST/model_fn_eager.ccl" <<'EOF'
(Executable_Manifest
  identity => "com.cubit-os.ml.eager-spam"
  version => "0.1.0"
  app => (App_Declaration.Model_Function [
           (Model_Function_Offer
             signature => "com.cubit-os.ml.email-spam@1"
             activation => Activation_Mode.Eager
             ram_ceiling_mb => 24
             max_clients => 1)])
  requests => [
    (service "logstore" "logstore")])
EOF

if "$MANIFEST_BIN" "$CATALOG" "$TMPDIR_TEST/model_fn_eager.ccl" --output "$TMPDIR_TEST/eager.S" 2>/dev/null; then
  echo "  [FAIL] ccl-manifest should have rejected Eager Model_Function" >&2
  exit 1
fi
echo "  [PASS] ccl-manifest rejects Eager Tier 1 Model_Function"

echo "ALL COMP-001.1 / COMP-001.6 CHECKS PASSED"
