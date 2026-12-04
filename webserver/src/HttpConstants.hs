
module HttpConstants where

statusCodeMap :: [(Int, String)]
statusCodeMap =
    [ (100, "Continue")
    , (101, "Switching Protocols")
    , (102, "Processing")
    , (103, "Early Hints")
    , (200, "OK")
    , (201, "Created")
    , (202, "Accepted")
    , (203, "Non-Authoritative Information")
    , (204, "No Content")
    , (205, "Reset Content")
    , (206, "Partial Content")
    , (207, "Multi-Status")
    , (208, "Already Reported")
    , (226, "IM Used")
    , (300, "Multiple Choices")
    , (301, "Moved Permanently")
    , (302, "Found")
    , (303, "See Other")
    , (304, "Not Modified")
    , (305, "Use Proxy")
    , (307, "Temporary Redirect")
    , (308, "Permanent Redirect")
    , (400, "Bad Request")
    , (401, "Unauthorized")
    , (402, "Payment Required")
    , (403, "Forbidden")
    , (404, "Not Found")
    , (405, "Method Not Allowed")
    , (406, "Not Acceptable")
    , (407, "Proxy Authentication Required")
    , (408, "Request Timeout")
    , (409, "Conflict")
    , (410, "Gone")
    , (411, "Length Required")
    , (412, "Precondition Failed")
    , (413, "Payload Too Large")
    , (414, "URI Too Long")
    , (415, "Unsupported Media Type")
    , (416, "Range Not Satisfiable")
    , (417, "Expectation Failed")
    , (418, "I'm a teapot")
    , (421, "Misdirected Request")
    , (422, "Unprocessable Entity")
    , (423, "Locked")
    , (424, "Failed Dependency")
    , (425, "Too Early")
    , (426, "Upgrade Required")
    , (428, "Precondition Required")
    , (429, "Too Many Requests")
    , (431, "Request Header Fields Too Large")
    , (451, "Unavailable For Legal Reasons")
    , (500, "Internal Server Error")
    , (501, "Not Implemented")
    , (502, "Bad Gateway")
    , (503, "Service Unavailable")
    , (504, "Gateway Timeout")
    , (505, "HTTP Version Not Supported")
    , (506, "Variant Also Negotiates")
    , (507, "Insufficient Storage")
    , (508, "Loop Detected")
    , (510, "Not Extended")
    , (511, "Network Authentication Required")
    ]

statusContinue :: Int
statusContinue = 100
statusSwitchingProtocols :: Int
statusSwitchingProtocols = 101
statusProcessing :: Int
statusProcessing = 102
statusEarlyHints :: Int
statusEarlyHints = 103
statusOK :: Int
statusOK = 200
statusCreated :: Int
statusCreated = 201
statusAccepted :: Int
statusAccepted = 202
statusNonAuthoritativeInformation :: Int
statusNonAuthoritativeInformation = 203
statusNoContent :: Int
statusNoContent = 204
statusResetContent :: Int
statusResetContent = 205
statusPartialContent :: Int
statusPartialContent = 206
statusMultiStatus :: Int
statusMultiStatus = 207
statusAlreadyReported :: Int
statusAlreadyReported = 208
statusIMUsed :: Int
statusIMUsed = 226
statusMultipleChoices :: Int
statusMultipleChoices = 300
statusMovedPermanently :: Int
statusMovedPermanently = 301
statusFound :: Int
statusFound = 302
statusSeeOther :: Int
statusSeeOther = 303
statusNotModified :: Int
statusNotModified = 304
statusUseProxy :: Int
statusUseProxy = 305
statusTemporaryRedirect :: Int
statusTemporaryRedirect = 307
statusPermanentRedirect :: Int
statusPermanentRedirect = 308
statusBadRequest :: Int
statusBadRequest = 400
statusUnauthorized :: Int
statusUnauthorized = 401
statusPaymentRequired :: Int
statusPaymentRequired = 402
statusForbidden :: Int
statusForbidden = 403
statusNotFound :: Int
statusNotFound = 404
statusMethodNotAllowed :: Int
statusMethodNotAllowed = 405
statusNotAcceptable :: Int
statusNotAcceptable = 406
statusProxyAuthenticationRequired :: Int
statusProxyAuthenticationRequired = 407
statusRequestTimeout :: Int
statusRequestTimeout = 408
statusConflict :: Int
statusConflict = 409
statusGone :: Int
statusGone = 410
statusLengthRequired :: Int
statusLengthRequired = 411
statusPreconditionFailed :: Int
statusPreconditionFailed = 412
statusPayloadTooLarge :: Int
statusPayloadTooLarge = 413
statusURITooLong :: Int
statusURITooLong = 414
statusUnsupportedMediaType :: Int
statusUnsupportedMediaType = 415
statusRangeNotSatisfiable :: Int
statusRangeNotSatisfiable = 416
statusExpectationFailed :: Int
statusExpectationFailed = 417
statusImateapot :: Int
statusImateapot = 418
statusMisdirectedRequest :: Int
statusMisdirectedRequest = 421
statusUnprocessableEntity :: Int
statusUnprocessableEntity = 422
statusLocked :: Int
statusLocked = 423
statusFailedDependency :: Int
statusFailedDependency = 424
statusTooEarly :: Int
statusTooEarly = 425
statusUpgradeRequired :: Int
statusUpgradeRequired = 426
statusPreconditionRequired :: Int
statusPreconditionRequired = 428
statusTooManyRequests :: Int
statusTooManyRequests = 429
statusRequestHeaderFieldsTooLarge :: Int
statusRequestHeaderFieldsTooLarge = 431
statusUnavailableForLegalReasons :: Int
statusUnavailableForLegalReasons = 451
statusInternalServerError :: Int
statusInternalServerError = 500
statusNotImplemented :: Int
statusNotImplemented = 501
statusBadGateway :: Int
statusBadGateway = 502
statusServiceUnavailable :: Int
statusServiceUnavailable = 503
statusGatewayTimeout :: Int
statusGatewayTimeout = 504
statusHTTPVersionNotSupported :: Int
statusHTTPVersionNotSupported = 505
statusVariantAlsoNegotiates :: Int
statusVariantAlsoNegotiates = 506
statusInsufficientStorage :: Int
statusInsufficientStorage = 507
statusLoopDetected :: Int
statusLoopDetected = 508
statusNotExtended :: Int
statusNotExtended = 510
statusNetworkAuthenticationRequired :: Int
statusNetworkAuthenticationRequired = 511
