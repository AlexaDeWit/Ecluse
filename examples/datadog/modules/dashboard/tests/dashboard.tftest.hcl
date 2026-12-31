mock_provider "datadog" {}

variables {
  environment = "production"
  scope_tags = {
    ecluse_deployment = "platform-east"
    region            = "ca-central-1"
  }
}

run "default_scope_and_optional_sections" {
  command = plan
  assert {
    condition = alltrue(flatten([for queries in output.metric_queries : [for query in queries :
      strcontains(query.query, "ecluse_deployment:platform-east") &&
      strcontains(query.query, "region:ca-central-1") &&
      strcontains(query.query, "$env") && strcontains(query.query, "$service")
    ]]))
    error_message = "Every query must retain deployment scope and dashboard selectors."
  }
  assert {
    condition = alltrue([for id in keys(output.metric_queries) :
      !startswith(id, "advisory_") && !startswith(id, "pilot_") && !startswith(id, "mirror_") && id != "dredger"
    ])
    error_message = "Optional role panels must be absent by default."
  }
  assert {
    condition = alltrue(flatten([for queries in output.metric_queries : [for query in queries :
      !strcontains(query.query, "$advisory_ecosystem") && !strcontains(query.query, "p95:") && !strcontains(query.query, "p99:")
    ]]))
    error_message = "Defaults must not require advisory labels or percentile enablement."
  }
  assert {
    condition = alltrue([for widget in jsondecode(output.dashboard_json).widgets :
      widget.definition.type != "log_stream" ? true :
      strcontains(widget.definition.query, "ecluse_deployment:\"platform-east\"") &&
      strcontains(widget.definition.query, "$env") &&
      strcontains(widget.definition.query, "$service")
    ])
    error_message = "Logs must follow deployment, environment, and service selection."
  }
}

run "separate_roles_and_optional_statistics" {
  command = plan
  variables {
    sections     = { advisories = true, pilot = true, mirror = true, dredger = true, logs = false }
    instance_tag = "pod_name"
    services = {
      proxy   = ["ecluse-proxy-a", "ecluse-proxy-b"]
      mirror  = ["ecluse-mirror"]
      dredger = ["ecluse-dredger"]
      pilot   = ["ecluse-pilot"]
    }
    latency_statistics = { "http.server.request.duration" = ["avg", "p95"] }
    metric_names       = { "http.server.request.count" = "otel.http.requests" }
    http_tag_keys      = { status = "http.status_code" }
    thresholds         = { advisory_age = 3600 }
    external_panels = [{
      title  = "Existing attributed log ingestion"
      metric = "example.logs.ingested_bytes"
      role   = "proxy"
      rate   = true
      unit   = "B/s"
    }]
  }
  assert {
    condition = (
      strcontains(output.metric_queries.mirror_outcomes[0].query, "service:ecluse-mirror") &&
      !strcontains(output.metric_queries.mirror_outcomes[0].query, "service:ecluse-proxy") &&
      strcontains(output.metric_queries.mirror_enqueue[0].query, "service:ecluse-proxy-a OR service:ecluse-proxy-b") &&
      strcontains(output.metric_queries.pilot_runs[0].query, "service:ecluse-pilot")
    )
    error_message = "Select the service that emits each role's signal."
  }
  assert {
    condition = (
      strcontains(output.metric_queries.advisory_age[0].query, "$advisory_ecosystem") &&
      !strcontains(output.metric_queries.traffic[0].query, "$advisory_ecosystem") &&
      strcontains(output.metric_queries.traffic[0].query, "otel.http.requests") &&
      strcontains(output.metric_queries.traffic[0].query, "by {http.status_code}")
    )
    error_message = "Scope advisory queries separately and apply ingestion overrides."
  }
  assert {
    condition = (
      alltrue([for query in output.metric_queries.memory_ratio : strcontains(query.query, "by {pod_name}")]) &&
      anytrue([for query in output.metric_queries.http_latency : startswith(query.query, "p95:")]) &&
      alltrue([for query in output.metric_queries.upstream_latency : startswith(query.query, "avg:")])
    )
    error_message = "Match instance groups and keep percentile opt-in per metric."
  }
  assert {
    condition = (
      strcontains(output.metric_queries.external_0[0].query, "ecluse_deployment:platform-east") &&
      alltrue([for widget in jsondecode(output.dashboard_json).widgets : widget.definition.type != "log_stream"])
    )
    error_message = "Scope external queries and remove disabled log widgets."
  }
}

run "reject_unscoped_deployment" {
  command = plan
  variables { scope_tags = {} }
  expect_failures = [var.scope_tags]
}
run "reject_scope_query_injection" {
  command = plan
  variables { scope_tags = { deployment = "production OR env:*" } }
  expect_failures = [var.scope_tags]
}
run "reject_unknown_metric" {
  command = plan
  variables { metric_names = { "ecluse.does.not.exist" = "custom.unknown" } }
  expect_failures = [datadog_dashboard_json.this]
}
run "reject_disabled_threshold" {
  command = plan
  variables { thresholds = { advisory_age = 3600 } }
  expect_failures = [datadog_dashboard_json.this]
}
run "reject_scalar_percentiles" {
  command = plan
  variables { latency_statistics = { "ecluse.serve.decision" = ["p95"] } }
  expect_failures = [datadog_dashboard_json.this]
}

run "context_links_preserve_scope_and_quote_values" {
  command = plan
  variables {
    scope_tags = { deployment = "arn:aws:ecs:ca-central-1:123456789012:cluster/platform" }
    services   = { proxy = ["ecluse-proxy"] }
  }
  assert {
    condition = alltrue(flatten([
      for widget in jsondecode(output.dashboard_json).widgets :
      widget.definition.type == "group" ? flatten([
        for child in widget.definition.widgets : [
          for link in child.definition.custom_links :
          strcontains(link.link, "service:ecluse-proxy") &&
          strcontains(link.link, "{{$env}}") && strcontains(link.link, "{{$service}}") &&
          strcontains(link.link, "deployment:\"arn:aws:ecs:ca-central-1:123456789012:cluster/platform\"")
        ]
      ]) : []
    ]))
    error_message = "Investigation links must keep fixed services with wildcard selection and quote deployment values."
  }
  assert {
    condition = alltrue([
      for widget in jsondecode(output.dashboard_json).widgets :
      widget.definition.type != "log_stream" ? true :
      strcontains(widget.definition.query, "deployment:\"arn:aws:ecs:ca-central-1:123456789012:cluster/platform\"")
    ])
    error_message = "Log widgets must quote deployment values containing colons."
  }
}

run "mirror_publication_audits" {
  command = plan
  variables { sections = { mirror = true, logs = true } }
  assert {
    condition = anytrue([
      for widget in jsondecode(output.dashboard_json).widgets :
      widget.definition.type != "log_stream" ? false :
      widget.definition.title == "Mirror publication audits" &&
      strcontains(widget.definition.query, "status:info @data.event:mirror_publication") &&
      strcontains(widget.definition.query, "ecluse_deployment:\"platform-east\"") &&
      strcontains(widget.definition.query, "$env") && strcontains(widget.definition.query, "$service")
    ])
    error_message = "Mirror audit logs must retain deployment scope and select successful publication records."
  }
}

run "public_upstream_scope_rates_and_totals" {
  command = plan
  variables {
    sections = { mirror = true, dredger = true }
    services = {
      proxy   = ["ecluse-proxy"]
      mirror  = ["ecluse-worker"]
      dredger = ["ecluse-dredger"]
      pilot   = ["ecluse-pilot"]
    }
    metric_names      = { "ecluse.upstream.requests" = "otel.public.requests" }
    upstream_tag_keys = { host = "upstream_host", kind = "request_kind", status = "upstream_status" }
  }
  assert {
    condition = alltrue([for id in ["upstream_requests", "upstream_429", "upstream_30d"] :
      strcontains(output.metric_queries[id][0].query, "sum:otel.public.requests{") &&
      strcontains(output.metric_queries[id][0].query, "ecluse_deployment:platform-east") &&
      strcontains(output.metric_queries[id][0].query, "region:ca-central-1") &&
      strcontains(output.metric_queries[id][0].query, "$env") &&
      strcontains(output.metric_queries[id][0].query, "$service") &&
      strcontains(output.metric_queries[id][0].query, "service:ecluse-dredger OR service:ecluse-proxy OR service:ecluse-worker") &&
      !strcontains(output.metric_queries[id][0].query, "service:ecluse-pilot") &&
      strcontains(output.metric_queries[id][0].query, "by {upstream_host}")
    ])
    error_message = "Public upstream panels must retain scope, public-reader services, and ingestion mappings."
  }
  assert {
    condition = (
      endswith(output.metric_queries.upstream_requests[0].query, ".as_rate()") &&
      endswith(output.metric_queries.upstream_429[0].query, ".as_rate()") &&
      strcontains(output.metric_queries.upstream_429[0].query, "upstream_status:429") &&
      !strcontains(output.metric_queries.upstream_requests[0].query, "upstream_status:") &&
      endswith(output.metric_queries.upstream_30d[0].query, ".as_count()") &&
      output.metric_queries.upstream_30d[0].aggregator == "sum"
    )
    error_message = "Show rates and exact 429 selection, with summed counts for the total."
  }
  assert {
    condition = anytrue(flatten([for widget in jsondecode(output.dashboard_json).widgets :
      widget.definition.type != "group" ? [] : [for child in widget.definition.widgets :
        child.definition.type != "query_table" ? false : (
          child.definition.time.type == "live" &&
          child.definition.time.unit == "day" &&
          child.definition.time.value == 30 &&
          child.definition.requests[0].response_format == "scalar"
        )
      ]
    ]))
    error_message = "The per-host table must total a fixed rolling 30-day window."
  }
}

run "disabled_section_is_not_a_public_reader" {
  command = plan
  variables {
    sections = { mirror = true }
    services = {
      proxy   = ["ecluse-proxy"]
      mirror  = ["ecluse-worker"]
      dredger = ["ecluse-dredger"]
      pilot   = ["ecluse-pilot"]
    }
  }
  assert {
    condition = (
      strcontains(output.metric_queries.upstream_requests[0].query, "(service:ecluse-proxy OR service:ecluse-worker)")
    )
    error_message = "A service whose section is off must stay out of the public-reader panels."
  }
}

run "embedded_public_reader_is_not_counted_twice" {
  command = plan
  variables { sections = { mirror = true } }
  assert {
    condition = (
      strcontains(output.metric_queries.upstream_requests[0].query, "(service:ecluse)") &&
      !strcontains(output.metric_queries.upstream_requests[0].query, "service:ecluse OR service:ecluse") &&
      strcontains(output.metric_queries.upstream_requests[0].query, "by {server.address}") &&
      strcontains(output.metric_queries.upstream_429[0].query, "status:429")
    )
    error_message = "Embedded roles share one service selector and default host and status mappings."
  }
}

run "reject_upstream_tag_injection" {
  command = plan
  variables { upstream_tag_keys = { host = "server.address} OR env:*" } }
  expect_failures = [var.upstream_tag_keys]
}
