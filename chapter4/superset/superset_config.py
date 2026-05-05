import os

SECRET_KEY = os.environ.get("SUPERSET_SECRET_KEY", "lorawan-superset-local-development-secret")
ENABLE_PROXY_FIX = True
WTF_CSRF_ENABLED = False
TALISMAN_ENABLED = False
PUBLIC_ROLE_LIKE = "Gamma"
FEATURE_FLAGS = {
    "DASHBOARD_NATIVE_FILTERS": True,
    "ENABLE_TEMPLATE_PROCESSING": True,
}
