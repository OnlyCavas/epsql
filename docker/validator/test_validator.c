// clang-format off
#include "postgres.h"
#include "fmgr.h"
#include "libpq/oauth.h"
#include "utils/elog.h"
// clang-format on

PG_MODULE_MAGIC;

static bool validate_token(const ValidatorModuleState *state, const char *token,
                           const char *role, ValidatorModuleResult *res) {
  elog(LOG, "test_validator called, role=%s", role);
  res->authorized = true;
  res->authn_id = pstrdup(role);
  return true;
}

static const OAuthValidatorCallbacks callbacks = {
    PG_OAUTH_VALIDATOR_MAGIC,
    .validate_cb = validate_token,
};

const OAuthValidatorCallbacks *_PG_oauth_validator_module_init(void) {
  elog(LOG, "test_validator loaded");
  return &callbacks;
}
