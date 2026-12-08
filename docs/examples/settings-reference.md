| Key | Type | Required | Default | Description |
| --- | --- | --- | --- | --- |
| <code>host</code> | string | yes |  |  |
| <code>port</code> | integer, 1 to 65535 | yes |  | TCP port to listen on |
| <code>level</code> | one of Debug, Info, Warn | yes |  |  |
| <code>db</code> | object | yes |  |  |
| <code>db.url</code> | string | yes |  | Database connection string |
| <code>db.pool</code> | integer | yes |  |  |
| <code>token</code> | string (secret) | yes |  | Bearer token for the admin endpoints |
