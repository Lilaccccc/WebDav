package com.example.webdav.storage

import java.time.Instant

final case class FileResource(
    path: String,
    name: String,
    isDirectory: Boolean,
    size: Long,
    lastModified: Instant,
    created: Instant,
    contentType: Option[String],
    etag: String
)
