!> REMPLACE OU AJOUTE NOM AU DICTIONNAIRE COMMON/PAIR/...
!> Called via PAIRES(NOMUSAG, VARUU, VARVV, VARMODULE, VARDIR) directive
subroutine pairvct(nomusag, varuu, varvv, varmodule, vardir)
    use app
    implicit none

    !> Name given by the user in the PAIRES directive
    integer, intent(in) :: nomusag(2)
    !> Name of the first variable in the pair
    integer, intent(in) :: varuu
    !> Name of the second variable in the pair
    integer, intent(in) :: varvv
    ! SI VARMODULE .NE. 0, NOM DE 2 CARACTERES IDENTIFIANT LE CHAMP DE SORTIE VITESSE DU VENT  EX:"UV"
    ! SI VARMODULE .EQ. 0, INTERPOLATION DE 2 CHAMPS AVEC ORIENTATION GEOGRAPHIQUE
    ! NOM DU PREMIER CHAMP POUR LA SORTIE=VARUU
    ! NOM DU DEUXIEME CHAMP=VARVV
    integer, intent(in) :: varmodule
    !> Variable name for the wind direction
    integer, intent(in) :: vardir

    integer, external :: argdims

    character(len = 8) :: cnomusr
    character(len = 4) :: cvaruu
    character(len = 4) :: cvarvv
    character(len = 4) :: ccontrl
    character(len = 4) :: cvarwd
    integer :: i, nw

#include "defin.cdk90"
#include "pairs.cdk90"

    if (npairuv < 3 .or. npairuv > 5) then
        call app_log(APP_ERROR, 'pairvct: Check PAIRES directives for 3 or 4 arguments')
        return
    endif

    nw = min(argdims(1), 2)
    write (cnomusr, '(2a4)') (nomusag(i), i = 1, nw)

    if (varuu == 0 .and. varvv == 0 .and. varmodule == 0 .and. vardir == 0) then
        cvaruu = ''
        cvarvv = ''
        ccontrl = ''
        cvarwd = ''
    else
        write (cvaruu, '(a4)') varuu
        write (cvarvv, '(a4)') varvv
        write (ccontrl, '(a4)') varmodule
        write (cvarwd, '(a4)') vardir

        if (varmodule == 0) ccontrl = '??'
        if (vardir == 0) cvarwd = '??'
    endif

    write (app_msg, *) 'pairvct: PAIRES: ', cnomusr, cvaruu, cvarvv, ccontrl, cvarwd
    call app_log(APP_INFO, app_msg)

    call pairvc2(cnomusr, cvaruu, cvarvv, ccontrl, cvarwd)
end


!> REMPLACE OU AJOUTE NOM AU DICTIONNAIRE COMMON/PAIR/...
subroutine pairvc2(cnomusr, cvaruu, cvarvv, ccontrl, cvarwd)
    use app
    implicit none

    !  IN    VARMODULE  SI VARMODULE .NE.0 NOM DE 2 CARACTERES IDENTIFIANT
    !                 LE CHAMP DE SORTIE VITESSE DU VENT  EX:"UV"
    !                 SI VARMODULE.EQ.0 INTERPOLATION DE 2 CHAMPS AVEC ORIENTATION
    !                 GEOGRAPHIQUE NOM DU PREMIER CHAMP POUR LA SORTIE = VARUU
    !                 NOM DU DEUXIEME CHAMP = VARVV

    !> User defined pair name
    character(len = 8), intent(in) :: cnomusr
    !> Variable name of the first pair component
    character(len = 4), intent(in) :: cvaruu
    !> Variable name of the second pair component
    character(len = 4), intent(in) :: cvarvv
    character(len = 4), intent(in) :: ccontrl
    !> Variable name for the wind direction
    character(len = 4), intent(in) :: cvarwd

#include "defin.cdk90"
#include "pairs.cdk90"

    integer :: np, nextp
    logical :: remplac

    ! Verifier si nom existe dans la table si oui on remplace si non on ajoute si la table n'est pas pleine
    remplac = .false.
    do np = 1, npair
        if (cnomusr == paire(np)(1:8)) then
            if (cvaruu == '' .and. cvarvv == '' .and. ccontrl == '' .and. cvarwd == '') then
                ! Delete existing pair
                write (app_msg, *) 'pairvct: deleting pair ', cnomusr
                call app_log(APP_INFO, app_msg)
                do nextp = np, npair - 1
                    paire(nextp) = paire(nextp + 1)
                enddo
                npair = npair - 1
                return
            else
                ! Update existing pair
                paire(np)( 9:12) = cvaruu
                paire(np)(13:16) = cvarvv
                paire(np)(17:20) = ccontrl
                paire(np)(21:24) = cvarwd
                remplac = .true.
                write (app_msg, *) 'pairvct: PAIRE(NP): ', paire(np)
                call app_log(APP_INFO, app_msg)
                exit
            endif
        endif
    enddo

    if (remplac) then
        call app_log(APP_INFO, 'pairvct: 2 pair variables replaced')
        return
    endif

    ! Si on n'a pas remplace dans la table on ajoute
    npair = npair + 1
    if (npair > NPAIRMX) then
        write(app_msg, "(1x, 'pairvct: Too many pairs in table NPAIR = ', i5, ' NPAIRMX = ', i5)") npair, npairmx
        call app_log(APP_ERROR, app_msg)
        return
    endif

    paire(np)( 1: 8) = cnomusr
    paire(np)( 9:12) = cvaruu
    paire(np)(13:16) = cvarvv
    paire(np)(17:20) = ccontrl
    paire(np)(21:24) = cvarwd
    write (app_msg, *) 'pairvct: PAIRE(NP): ', paire(np)
    call app_log(APP_INFO, app_msg)
end
