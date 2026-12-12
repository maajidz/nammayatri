# Local packages for docker-mobility cabal CI (must match cabal.project.mobility-docker).
{ lib, root }:
let
  pkg = path: { source = root + path; };
in
{
  dynamic-offer-driver-drainer = pkg "/app/provider-platform/dynamic-offer-driver-drainer";
  dynamic-offer-driver-app = pkg "/app/provider-platform/dynamic-offer-driver-app/Main";
  driver-offer-allocator = pkg "/app/provider-platform/dynamic-offer-driver-app/Allocator";
  rider-app-drainer = pkg "/app/rider-platform/rider-app-drainer";
  rider-app = pkg "/app/rider-platform/rider-app/Main";
  rider-app-scheduler = pkg "/app/rider-platform/rider-app/Scheduler";
  lib-dashboard = pkg "/app/dashboard/Lib";
  kafka-consumers = pkg "/app/kafka-consumers";
  passetto-lib = pkg "/lib/passetto-lib";
  beckn-spec = pkg "/lib/beckn-spec";
  beckn-services = pkg "/lib/beckn-services";
  payment = pkg "/lib/payment";
  shared-services = pkg "/lib/shared-services";
  gtfs-data-server = pkg "/lib/gtfs-data-server";
  bms-backend = pkg "/lib/bms-backend";
  location-updates = pkg "/lib/location-updates";
  special-zone-a = pkg "/lib/special-zone";
  scheduler = pkg "/lib/scheduler";
  sessionizer-metrics = pkg "/lib/sessionizer-metrics";
  yudhishthira = pkg "/lib/yudhishthira";
  incentive-journey = pkg "/lib/incentive-journey";
  permit = pkg "/lib/permit";
  config-pilot = pkg "/lib/config-pilot";
  finance-kernel = pkg "/lib/finance-kernel";
  producer = pkg "/lib/producer";
  whatsapp-bot = pkg "/lib/whatsapp-bot";
  utils = pkg "/lib/utils";
  external = pkg "/lib/external";
  webhook = pkg "/lib/webhook";
  dashcam = pkg "/lib/dashcam";
  behavior-tracker = pkg "/lib/behavior-tracker";
  consequence-engine = pkg "/lib/consequence-engine";
  communication-engine = pkg "/lib/communication-engine";
  behavior-engine = pkg "/lib/behavior-engine";
  shuttle-route-planner = pkg "/lib/shuttle-route-planner";
}