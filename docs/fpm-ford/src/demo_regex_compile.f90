   program demo_regex_compile
   use iso_fortran_env, only: int32
   use M_unicode__regex, only : regex_t, match_t
   use M_unicode__regex, only : regex_compile, regex_search, regex_replace
   use M_unicode__convert, only : utoc, ctou
   implicit none
   type(regex_t)                :: re
   type(match_t)                :: m
   integer(int32), allocatable  :: txt(:), out(:)
   character(len=:),allocatable :: pat
   integer                      :: i
      pat='🛸'
      re = regex_compile(utoc(pat))
      if (.not. re%valid) error stop 'Invalid pattern'
      txt = utoc('here a 🛸, there a 🛸, everywhere a 🛸 🛸')
      m = regex_search(re, txt)
      if (m%matched) then
         print '(A)', ctou(txt)
         do i=0,size(m%start_pos)-1
            if(m%end_pos(i).lt.m%start_pos(i))exit
            print *, m%start_pos(i),m%end_pos(i)
            print '(A)', ctou(txt(m%start_pos(i):m%end_pos(i)))
	 enddo
      endif
      out = regex_replace(re, txt, utoc('ship'))
      print '(A)', ctou(out)
   end program demo_regex_compile
