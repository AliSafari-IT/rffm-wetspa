!> Command-line entry point: `wetspa <config.nml>`.
!> Exit codes: 0 success, 1 usage error, 2 input or run error.
program wetspa
  use wetspa_config, only: config_t, read_config
  use wetspa_model, only: run_model, model_version
  implicit none
  type(config_t) :: cfg
  character(len=1024) :: arg

  if (command_argument_count() /= 1) then
    write (*, '(a)') 'usage: wetspa <config.nml>'
    write (*, '(a)') '       wetspa --version'
    error stop 1
  end if
  call get_command_argument(1, arg)
  if (trim(arg) == '--version' .or. trim(arg) == '-V') then
    write (*, '(a)') 'wetspa '//model_version
    stop
  end if
  call read_config(trim(arg), cfg)
  call run_model(cfg)
end program wetspa
