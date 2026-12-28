import {
  Shield, Coins, Health, Logistics, Capture, Radar, Crosshair, Baro, Cloud, Award,
  type IconComponent,
} from '@icons'

export interface CfgCategory {
  key: string
  label: string
  icon: IconComponent
  fields: string[]
}

/**
 * Groups Cfg's top-level fields into UI categories. Any field present in the
 * schema but not listed here automatically falls into the "Other" bucket
 * (see ConfigEditorPage) — new Cfg fields never silently disappear from the
 * editor, they just show up uncategorized until someone adds them here.
 */
export const CFG_CATEGORIES: CfgCategory[] = [
  {
    key: 'server', label: 'Server & Access', icon: Shield,
    fields: ['admins', 'banned', 'rules', 'name_filter', 'lock_sides', 'side_switches', 'shutdown', 'max_msgs_per_second', 'netidx_base'],
  },
  {
    key: 'economy', label: 'Points & Economy', icon: Coins,
    fields: ['points', 'objective_start_points', 'smart_commander'],
  },
  {
    key: 'lives', label: 'Lives & Combat Rules', icon: Health,
    fields: ['life_types', 'default_lives', 'limited_lives', 'era', 'last_stand', 'war_will', 'story', 'under_attack'],
  },
  {
    key: 'logistics', label: 'Cargo & Logistics', icon: Logistics,
    fields: [
      'cargo', 'c130_cargo', 'c130_cargo_template', 'helo_cargo', 'helo_cargo_template',
      'crate_template', 'crate_load_distance', 'crate_spread', 'max_crates', 'ground_vehicle_cargo',
      'warehouse', 'ai_air_stock', 'logi_from_scenery', 'runway_damage', 'bridges', 'helo_insertion', 'logistics_exclusion', 'supply_alert_threshold', 'supply_auto_convoy_delay_secs',
      'factory', 'repair_crate', 'emergency_repair', 'repair_time', 'repair_supply_cost', 'deploy_supply_cost',
    ],
  },
  {
    key: 'objectives', label: 'Objectives & Deployables', icon: Capture,
    fields: ['deployables', 'troops', 'dismount', 'unit_classification', 'extra_fixed_wing_objectives', 'frontline', 'actions', 'capture_consolidation_secs', 'population_scaling', 'ai_fill'],
  },
  {
    key: 'airdefense', label: 'SAM Sites & Air Defense', icon: Radar,
    fields: [
      'special_sam_sites', 'special_sam_capture_radius_m', 'special_sam_repair_time', 'special_sam_wake_distance',
      'garrison_layouts',
      'radar_physics', 'iadn', 'elint', 'player_recon', 'gci_briefing',
      'ground_radar_ewrs', 'airborne_ewrs', 'ewr_mode', 'ewr_delay', 'ewr_cull_distance',
    ],
  },
  {
    key: 'jtac', label: 'JTAC & Targeting', icon: Crosshair,
    fields: [
      'airborne_jtacs', 'jtac_priority', 'artillery', 'artillery_mission_range', 'artillery_min_range', 'alcm_mission_range',
      'weapon_target_exclusions', 'threatened_distance', 'threatened_cooldown', 'threat_remnant_pct',
    ],
  },
  {
    key: 'performance', label: 'Culling & Performance', icon: Baro,
    fields: [
      'unit_cull_distance', 'ground_vehicle_cull_distance', 'ai_air_wake_distance', 'rear_area_distance', 'lr_cull_distance', 'cull_after',
      'slow_timed_events_freq', 'weapon_spawn_radius', 'weapon_spawn_expiry_secs',
    ],
  },
  {
    key: 'environment', label: 'Environment', icon: Cloud,
    fields: ['weather_effects', 'time_of_day_effects'],
  },
  {
    key: 'campaign', label: 'Campaign & Events', icon: Award,
    fields: ['campaign_events', 'air_life', 'modern_war', 'auto_reset', 'carrier', 'pilot_experience', 'csar'],
  },
]
