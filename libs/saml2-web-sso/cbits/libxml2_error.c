#include <libxml/xmlerror.h>

void saml2_web_sso_ignore_libxml2_error(void *context, const xmlError *error)
{
  (void)context;
  (void)error;
}
