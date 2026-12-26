# The AI API on AWS: a request signed with AWS Signature Version 4
# (Amazon Bedrock with auth = "sigv4", Claude Platform on AWS).  Both kinds
# are untested: no request has been sent with them.
#
# Claude Platform on AWS signs with the service name aws-external-anthropic
# (shared/claude-platform-on-aws.md).  For Bedrock (Mantle) the reference
# gives the host, bedrock-mantle.<region>.api.aws; the page for Claude in
# Amazon Bedrock signs its example with aws:amz:<region>:bedrock-mantle.
# So a Bedrock connection signs with "bedrock-mantle" (httr2 would take
# "bedrock" from the host); `aws_service` overrides it.  The older
# entrance bedrock-runtime signs with "bedrock" (claude-on-amazon-bedrock-legacy:
# --aws-sigv4 "aws:amz:us-west-2:bedrock", with x-amz-security-token).

.ai_api_auth_aws <- function(req, conn, keys) {
  service <- switch(conn$kind,
                    claude_platform_aws = "aws-external-anthropic",
                    bedrock_runtime = conn$aws_service %||% "bedrock",
                    conn$aws_service %||% "bedrock-mantle")
  httr2::req_auth_aws_v4(req, aws_access_key_id = keys$id, aws_secret_access_key = keys$secret,
                         aws_session_token = keys$token, aws_service = service,
                         aws_region = conn$region)
}
