module HTTPServer where

data UUID state_var = HTTPValue
  { record_field :: state_var
  }

bad_value :: UUID state_var -> state_var
bad_value HTTPValue{record_field = state_var} = state_var
