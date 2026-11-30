# Changelog

## iker 0.9.7

### Enhancement

- \[call_api\] Add query parameters as optional argument \#54
- \[with_cache\] Create cache directory if it does not exist \#53
- \[call_api\] Set default value for header parameter \#52
- \[github\] Test url for ending character \#48

### Feature

- Implement GitHub changelog function \#51

### QA

- Improve reset_cache test coverage \#50

## iker 0.9.6

API Connector: Setup the API functions.

### Enhancement

- \[with_cache\] Expression arguments need to be evaluated \#46
- \[misc\] Should DATA_HOME environment variable be replaced by
  R_IKER\_\* \#39
- \[API\] Link load / save data to Supabase API call \#38
- \[cache\] Implement auto cleanup \#35
- \[API\] Implement cache size limit \#34
- \[github\] Implement pages \#31

### Feature

- Implement reset_cache function \#45
- Implement clear_cache function \#44
- \[misc\] Implement function to generate random string \#32
- \[api\] Implement supabase API helpers \#30
- \[api\] Implement GitHub API helper \#27
- \[api\] Implement API call function \#23
- \[misc\] wrap parameters into a connector list object \#21

### Bug

- Erreur dans unserialize : ‘connection’ doit être une connexion \#42

### Documentation

- \[doc\] Implement connector vignettes \#40
- \[misc\] Setup package documentation \#33

### QA

- [QA](#qa) Implement test coverage for the new features \#37
- [QA](#qa) Testing from_POSIXct fails on linux \#29

### Internal

- \[misc\] Update installation procedure \#36
