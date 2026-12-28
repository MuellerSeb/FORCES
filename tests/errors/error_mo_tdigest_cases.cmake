# case | expected diagnostic
set(error_cases
  "self_merge|source and destination must differ"
  "merge_overflow|total weight overflow"
  "zero_weight|weight must be positive"
  "nonfinite_weight|weight must be finite"
  "weight_count|values and weights must have the same length"
  "invalid_sample_weight|weight must be positive"
  "query_unprepared|call prepare_queries before evaluating"
  "batch_length|input and output lengths differ")
if(FORCES_WITH_NETCDF)
  list(APPEND error_cases
    "centroid_weight|centroid weight must be positive"
    "centroid_nan|centroid values and weights must be finite"
    "inconsistent_weight|inconsistent total weight"
    "endpoint_weights|combined endpoint weight exceeds total"
    "centroid_offsets|offsets must start at zero and be monotone"
    "legacy|unsupported backend or schema"
    "orientation|restart grid orientation differs"
    "mask|digest map mask differs from grid"
    "mask_extra_id|digest map mask differs from grid"
    "packed_order|invalid packed cell order"
    "dimension_order|wrong restart dimension order"
    "packed_offsets|invalid grid packed offsets"
    "write_axes|restart grid coordinates differ")
endif()
