# scala-webdav

基于 Scala 3 + http4s (Ember) + Cats Effect 3 的 WebDAV 服务端实现，覆盖 RFC 4918 的 Class 1 与 Class 2（锁定）。

## 环境要求

- JDK 17+（开发时使用 Zulu 27）
- sbt 1.13.x（`project/build.properties` 已固定 1.13.2）

主要依赖版本（均已实际解析并通过编译/测试）：

| 依赖 | 版本 |
| --- | --- |
| Scala | 3.10.1 |
| http4s (ember-server / dsl / ember-client) | 0.23.39 |
| cats-effect | 3.7.1 |
| fs2 (core / io) | 3.15.0 |
| pureconfig-core | 0.17.12 |
| scala-xml | 2.5.0 |
| log4cats-slf4j | 2.8.0 |
| logback-classic | 1.5.38 |
| munit-cats-effect | 2.2.1 |
| sbt-assembly | 2.5.0 |

## 构建与运行

```bash
sbt compile        # 编译
sbt test           # 66 个用例（配置校验 / XML 防护 / 属性存储 / 存储层 / 路由级集成）
sbt run            # 使用 classpath 上的 conf/application.conf 启动
sbt assembly       # 打包为 target/scala-3.10.1/scala-webdav-assembly-0.1.0.jar
```

指定外部配置文件：

```bash
sbt "run --config /path/to/application.conf"
# 或
java -jar target/scala-3.10.1/scala-webdav-assembly-0.1.0.jar --config /path/to/application.conf
```

可用的环境变量覆盖（定义在 `conf/application.conf` 中）：

| 变量 | 作用 |
| --- | --- |
| `WEBDAV_PASSWORD` | `password-env` 引用的用户密码 |
| `WEBDAV_PORT` | 监听端口 |
| `WEBDAV_LOG_LEVEL` | 根日志级别 |

配置优先级：`--config` 指定文件 > 环境变量 > classpath 默认配置（`conf/application.conf`）。`--config` 文件会 `withFallback` 到默认配置，因此只需写要覆盖的字段。

> 本机 sbt 未加入 PATH 时可使用绝对路径调用：`C:\Users\51032\AppData\Local\Coursier\bin\sbt.bat`。

## 配置说明

```hocon
webdav {
  server {
    host = "0.0.0.0"
    port = 8080                      # 或 ${?WEBDAV_PORT}
    shutdown-timeout = "10s"
    max-connections = 256
  }

  storage {
    max-file-size = "512MB"          # 单文件写入上限，超过返回 413
    allow-create = true
    allow-delete = true
    allow-overwrite = true
    follow-symlinks = false          # false 一律拒绝；true 只允许根内链接并禁止逃逸根目录
    max-propfind-entries = 10000     # 单次 PROPFIND 条目上限，超过返回 507
    max-xml-size = "1MB"             # PROPFIND/PROPPATCH/LOCK/MKCOL 请求体上限
    max-properties-per-resource = 1000  # 单个资源的死属性数量上限
    max-property-size = "64KB"       # 单个死属性大小上限
    max-properties-size = "256KB"    # 单个资源的所有死属性总大小上限
  }

  auth {
    enabled = true
    realm = "WebDAV"
    users = [
      {
        username = "webdav"
        password-env = "WEBDAV_PASSWORD"   # password / password-hash / password-env 三选一
        permissions = [read, write, delete]
        # mounts = ["/dav"]                # 缺省允许访问全部挂载点
      }
    ]
  }

  mounts = [
    { path = "/dav", root = "./data", read-only = false }
  ]

  protocol {
    enabled-methods = ["OPTIONS","GET","HEAD","PUT","DELETE","PROPFIND","PROPPATCH","MKCOL","COPY","MOVE","LOCK","UNLOCK"]
    allow-infinite-depth = true      # Windows 资源管理器与 macOS Finder 需要 infinity
    lock { enabled = true, default-timeout = "300s", max-timeout = "3600s" }
  }

  logging { level = "INFO", access-log = true }
}
```

- 密码哈希格式：`pbkdf2-sha256$迭代次数$盐(base64)$哈希(base64)`，用 JDK 自带 PBKDF2 实现，不引入额外依赖；启动时校验迭代次数（1 万–500 万）、盐长度（8–64 字节）与哈希长度（32 字节），避免异常配置把 CPU 打满。
- 启动时会做配置校验（端口范围、未知方法名、重复/非法挂载路径、启用认证但无用户、密码来源冲突、引用不存在的挂载点、锁超时上限小于默认值、日志级别非法等），失败直接退出。
- 大小与时长写成字符串（`"512MB"`、`"300s"`），由 `ConfigValues` 解析。

## 已实现的方法与语义

| 方法 | 关键行为 |
| --- | --- |
| `OPTIONS` | 返回 `DAV: 1,2`、`Allow`、`MS-Author-Via: DAV`；不需要认证 |
| `GET` / `HEAD` | `ETag`、`Last-Modified`、`Accept-Ranges`、显式 `Content-Length`；按 RFC 9110 §13.2 顺序处理 `If-Match`（强比较）/ `If-Unmodified-Since` / `If-None-Match`（弱比较）/ `If-Modified-Since` / `If-Range`；命中 304 或 412；`Range` 返回 206 + `Content-Range`，越界 416；`getcontenttype` 按扩展名判定（不做系统 MIME 探测）；集合返回 HTML 列表 |
| `PUT` | 集合上 405；`If` / `If-Match` / `If-Unmodified-Since` / `If-None-Match: *` 条件；锁令牌校验（423）；`allow-create` / `allow-overwrite`；超过上限 413；201 / 204 |
| `DELETE` | 需要 delete 权限；集合要求 `Depth: infinity`；与死属性清理统一协调并支持失败回滚；204 |
| `MKCOL` | 带请求体 415；已存在 405；父路径缺失 409；201 |
| `PROPFIND` | 支持 `allprop` / `propname` / `prop`；缺省 `Depth: infinity`（RFC 4918 §9.1），`allow-infinite-depth=false` 时返回 403 + `propfind-finite-depth`；条目/目录层级超限 507；响应逐条目受限并发构造；逐条目 200 / 404 propstat |
| `PROPPATCH` | 207 响应；`DAV:` 命名空间下的活属性只读，返回 403 + `cannot-modify-protected-property`；同一请求里的 set 与 remove 原子生效；受死属性数量与大小限制约束 |
| `COPY` / `MOVE` | `Destination` 必填（支持路径与绝对 URL）；绝对 URL 的 scheme/host/port 必须与当前服务一致，否则 502；跨挂载点 502；同一路径 403；`Overwrite: F` 且目标存在 412；`Depth: 0` 400；MOVE 需要源与目标锁令牌、额外要求 delete 权限并遵守 `allow-delete`；源与目标同时加树形路径锁；覆盖时目标整体替换（先写临时路径再替换，失败回滚）；文件与死属性通过 `ResourceOperations` 统一协调并在失败时回滚 |
| `LOCK` | 空请求体 = 刷新，必须通过 `If` 头提交指向 Request-URI 的锁令牌（不接受 `Lock-Token` 替代，跨 URI 刷新返回 412）；只支持 exclusive + write（shared 返回 501）；资源不存在时在路径锁内用 `CREATE_NEW` 原子创建 lock-null 资源，锁创建失败会清理本次创建；冲突 423 + `no-conflicting-lock`；响应带 `Lock-Token` |
| `UNLOCK` | 204；无直接锁或令牌不匹配返回 409 + `lock-token-matches-request-uri` |

死属性持久化在挂载根目录下的 `.webdav-props/`，该目录不会出现在目录列表中，也无法通过 URL 访问（返回 404）。

## curl 冒烟示例

```bash
B=http://127.0.0.1:8080/dav
A="-u webdav:test123"

curl -i $A -X OPTIONS $B                                    # 200, DAV: 1,2
curl -i $A -T ./a.txt $B/a.txt                              # 201
curl -i $A $B/a.txt                                         # 200 + ETag/Content-Length
curl -i $A -H "Range: bytes=0-4" $B/a.txt                   # 206, Content-Range: bytes 0-4/12
curl -i $A -X MKCOL $B/dir                                  # 201
curl -s $A -X PROPFIND -H "Depth: 1" $B/dir                 # 207 multistatus

curl -i $A -X COPY -H "Destination: /dav/b.txt" $B/a.txt    # 201
curl -i $A -X MOVE -H "Destination: /dav/c.txt" $B/b.txt    # 201
curl -i $A -X COPY -H "Destination: /dav/c.txt" -H "Overwrite: F" $B/a.txt   # 412

TOKEN=$(curl -s -i $A -X LOCK --data-binary '<?xml version="1.0" encoding="utf-8"?><D:lockinfo xmlns:D="DAV:"><D:lockscope><D:exclusive/></D:lockscope><D:locktype><D:write/></D:locktype><D:owner><D:href>me</D:href></D:owner></D:lockinfo>' $B/a.txt \
  | grep -i '^Lock-Token:' | tr -d '\r' | sed 's/^[Ll]ock-[Tt]oken: //')
curl -i $A -X PUT --data-binary "x" $B/a.txt                # 423
curl -i $A -X PUT -H "If: ($TOKEN)" --data-binary "x" $B/a.txt   # 204
curl -i $A -X UNLOCK -H "Lock-Token: $TOKEN" $B/a.txt       # 204
curl -i $A -X DELETE $B/a.txt                               # 204
```

死属性往返：

```bash
curl -s $A -X PROPPATCH --data-binary '<?xml version="1.0" encoding="utf-8"?><D:propertyupdate xmlns:D="DAV:" xmlns:Z="http://ns.example.com/"><D:set><D:prop><Z:author>me</Z:author></D:prop></D:set></D:propertyupdate>' $B/a.txt
curl -s $A -X PROPFIND -H "Depth: 0" --data-binary '<?xml version="1.0" encoding="utf-8"?><D:propfind xmlns:D="DAV:" xmlns:Z="http://ns.example.com/"><D:prop><Z:author/></D:prop></D:propfind>' $B/a.txt
```

## 条件请求与协议范围

- 已支持的条件请求头：`If-Match`（强比较）、`If-None-Match`（弱比较）、`If-Modified-Since`、`If-Unmodified-Since`、`If-Range`（实体标签按强比较，日期按最后修改时间）；多个条件同时出现时按 RFC 9110 §13.2 的顺序求值。
- `If` 头严格区分 Untagged List（作用于 Request-URI）与 Tagged List（只作用于标签匹配的资源，COPY/MOVE 的目标条件单独求值）。
- 服务端 ETag 是 `W/"size-mtime"` 弱 ETag。按强比较规则，弱 ETag 不能通过 `If-Match`；`If-None-Match` 与 `If` 头中的 ETag 使用弱比较。
- 死属性单资源数量、单属性大小、单资源总大小和元数据读取大小均有独立上限（见 `storage.max-properties-*` 配置）。

## 客户端兼容性

- 响应 `href` 逐段百分号编码，集合带结尾斜杠（非 ASCII 文件名在 Windows 资源管理器下也能正确显示）。
- GET / HEAD 一律给出显式 `Content-Length`，不使用 chunked，避免部分客户端在 Range 与目录列表上出错。
- `DAV: 1,2` 与 `MS-Author-Via: DAV` 同时返回，Windows 资源管理器据此启用 WebDAV 重定向器。
- `allow-infinite-depth` 默认开启：Windows 资源管理器与 macOS Finder 的目录遍历会发送 `Depth: infinity`，关闭后这些客户端无法列目录。
- 只接受 Basic 认证，公网部署请放在 TLS 反向代理之后。
- `LOCK` 只支持 exclusive write 锁；shared write 与其他锁类型返回 501。

## 安全设计

- 路径解析拒绝 `..`、反斜杠、NUL、盘符前缀、编码斜杠（`%2F`）与非法 UTF-8 字节序列；写操作前再做真实路径校验（`toRealPath` 必须落在挂载根内），可拦截符号链接与 Windows junction 逃逸。
- `follow-symlinks=false` 时拒绝符号链接、junction 等特殊重解析点；开启时只允许解析结果仍位于挂载根目录内的链接，读取、写入、COPY、MOVE 与目录列举采用同一套语义，COPY 遇到目录环路会返回冲突。
- 读文件用 `Files.newByteChannel(..., NOFOLLOW_LINKS)` 打开句柄后再读，开启跟随时先解析到根内真实路径再打开：检查与真正打开之间被换成链接时直接失败。新建的临时/备份路径在改名后还会复核一次真实路径。
- 写操作通过支持祖先/子孙冲突检测的树形路径锁串行执行：PUT / MKCOL / DELETE / COPY / MOVE 都会锁定目标路径，COPY/MOVE 同时锁定源路径与目标路径，同一 Fiber 内可重入；配合"临时文件 + 原子替换"，并发写入只会留下某一次完整内容，也不会与父目录删除交错。
- 文件存储与死属性存储通过 `ResourceOperations` 协调：元数据变更先于文件变更，任一步失败都会用快照回滚，避免 MOVE 后死属性丢失或文件状态不一致。
- LOCK 创建 lock-null 使用路径锁 + `CREATE_NEW` 原子创建，与并发 PUT 串行，锁冲突时清理本次创建的空文件。
- `Destination` 绝对 URL 用 http4s URI 解析并校验 scheme/host/port（默认端口归一化），不一致返回 502；不信任客户端传入的 `X-Forwarded-Host`。
- XML 解析与请求体缓冲都放在 `IO.blocking` 中执行，不占用计算线程池。
- XML 解析使用禁用外部实体/DTD 的 SAX 配置，防御 XXE；嵌套深度（64）与节点数（20000）限制在解析阶段生效，超限立即中断。
- 请求体大小与写入大小双重限制，防止内存与磁盘被打满；PROPFIND 限制条目数与目录层级，死属性限制数量与大小。
- 密码比较使用常量时间比较；密码默认从环境变量读取，不落盘。
- MOVE 会让源资源消失，因此额外要求 delete 权限并遵守全局 `allow-delete`。
- 已知局限：`SecureDirectoryStream` 在 Windows 的 JDK 文件系统提供者上不存在，纯 Java 无法做到"基于目录句柄"的完全抗竞态；当前实现把窗口收窄到"校验 → 打开/创建"之间的一小段，高安全场景建议在专用用户下运行并配合操作系统级权限。反向代理部署时请确保代理传递正确的 `Host`（或绝对请求 URI），本服务不解析不可信的转发头。

## 目录结构

```
build.sbt / project/            构建定义
conf/application.conf           默认配置（同时进 classpath）
conf/logback.xml                日志配置
src/main/scala/com/example/webdav/
  Main.scala                    IOApp 入口
  auth/                         Authenticator、PasswordHash、Principal
  config/                       AppConfig、ConfigLoader、ConfigReaders、ConfigValues
  error/                        WebDavError（统一错误模型）
  lock/                         LockManager、LockInfo、Depth
  protocol/                     路由分发与各方法处理器、XmlCodec、Responses、WebDavHeaders、Conditions
  server/                       Ember 启动与访问日志中间件
  storage/                      Storage 抽象、LocalStorage、PathResolver、PropertyStore、ResourceOperations、PathLocks、FileResource
  xml/                          XmlNode、SecureXml
src/test/scala/com/example/webdav/
  ConfigSpec.scala              配置解析与校验
  XmlSpec.scala                 XML 深度/节点数/DTD 限制
  PropertyStoreSpec.scala       死属性原子更新与元数据清理
  StorageSpec.scala             存储层、路径解析与并发写入
  WebDavIntegrationSpec.scala   路由级端到端用例
```

## 与原方案的差异说明

- 只依赖 `pureconfig-core`（不引入 `pureconfig-generic-scala3`），全部 `ConfigReader` 手写，显式给出默认值与错误信息。
- 配置来源统一为 `conf/application.conf`（既是外部文件也是 classpath 默认值），不再区分多套 profile 文件。
- 没有引入独立的响应模型层：处理器直接构造 http4s `Response`，`Responses` 负责补齐通用头。
- `Storage` 接口为 `stat / list / read / write / createDirectory / copy / move / delete`，`write` 带 `maxBytes` 参数由存储层强制截断并抛 413。
- 锁只实现 exclusive write 锁，shared 锁返回 501；未做跨进程持久化（重启后锁失效）。
- 路径并发控制使用进程内树形锁（祖先/子孙冲突检测），不引入数据库或外部锁服务；多实例部署需要外部共享存储与分布式锁才能保证跨进程一致性。
- 死属性索引为进程内索引（启动时扫描 `.webdav-props` 构建），磁盘布局保持不变。
- 访问日志中间件命名为 `server/AccessLog.scala`，避免与 `org.http4s.HttpRoutes` 命名冲突。
