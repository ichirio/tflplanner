# The AI API on AWS: a request signed with AWS Signature Version 4
# (Amazon Bedrock with auth = "sigv4", Claude Platform on AWS).  Both kinds
# are untested: no request has been sent with them.
#
# Claude Platform on AWS signs with the service name aws-external-anthropic
# (shared/claude-platform-on-aws.md).  For Bedrock (Mantle) the reference
# gives the host, bedrock-mantle.<region>.api.aws, but not the service
# name: httr2 takes it from the host ("bedrock") -- not checked.  A
# Bedrock connection may name it (`aws_service`, e.g. "bedrock-mantle");
# none: the host's, as before.

.ai_api_auth_aws <- function(req, conn, keys) {
  service <- if (identical(conn$kind, "claude_platform_aws")) "aws-external-anthropic" else conn$aws_service
  httr2::req_auth_aws_v4(req, aws_access_key_id = keys$id, aws_secret_access_key = keys$secret,
                         aws_session_token = keys$token, aws_service = service,
                         aws_region = conn$region)
}
