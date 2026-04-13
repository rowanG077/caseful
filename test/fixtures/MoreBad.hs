module HttpApi where

data WrappedValue state_var = WrappedValue
  { inner_value :: state_var
  }

unwrap_value :: WrappedValue state_var -> state_var
unwrap_value WrappedValue{inner_value = inner_value'} = inner_value'
