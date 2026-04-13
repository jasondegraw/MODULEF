      subroutine core_term(vsurf)
c**********************************************************************
c****          subroutine core_term
c****          ------------------
c***********************************************************************
c****    but:         stopper le logiciel suncore
c****    ----
c****
c****    parametre d'entree:
c****    -------------------
c****    vsurf        tableau decrivant la surface utilisee
c***********************************************************************
c****    programmeur:    m. lapointe
c                        a. golgolab inria fevrier 1989
c***********************************************************************
      include '/usr/include/f77/usercore77.h'
      integer vsurf(*)
c
c     terminate suncore
c     -----------------
      call terminatedevice(button, 1)
      call terminatedevice(button, 2)
      call terminatedevice(button, 3)
c
c
      call terminatedevice(locator, 1)
c
      call closetempseg()
c
      call deselectvwsurf(vsurf)
      call terminatecore()
c
      end
