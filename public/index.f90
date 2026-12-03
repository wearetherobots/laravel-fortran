! Front controller. Compiled to public/index.cgi; lighttpd runs one process per request.
program index
  use fv_str
  use fv_kernel
  use fv_routing, only: route_list
  use routes_web, only: boot
  implicit none
  character(len=64) :: arg

  call boot()
  if (len(env('REQUEST_METHOD')) == 0 .and. command_argument_count() > 0) then
    call get_command_argument(1, arg)
    select case (trim(arg))
    case ('route:list')
      call route_list()
    case default
      write (*, '(A)') 'Unknown command: '//trim(arg)
    end select
  else
    call kernel_handle()
  end if
end program index
