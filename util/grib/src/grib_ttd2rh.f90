PROGRAM grib_ttd2rh
!--------------------------------------------------------------------------
! Legge due file grib con T e Td (campi corrispondenti), scrive un file con 
! il campo "umidita' relativa"
! Alternativa allo standard: vg6d_transform --output-variable-list=B13003,
! utile per files molto grandi che non stanno in memoria.
!  
!                                         Versione 1.0.0, Enrico 05/01/2026
!--------------------------------------------------------------------------
USE grib_api
USE missing_values
!USE termolib
USE grib2_utilities
IMPLICIT NONE

! 1.1 Variabili locali
REAL :: fr
REAL, ALLOCATABLE :: valuestt(:),valuestd(:),valuesrh(:)
INTEGER :: iftt,iftd,ifrh,igtt=0,igtd=0,igrh=0

INTEGER :: idp,kp,iret,ier,ni,nj,np,ni_sav,nj_sav,np_sav,gnov,nom,nocv,k,kg,nmiss
INTEGER :: entt,dtt,pctt,pntt,entd,dtd,pctd,pntd,enout
INTEGER :: clret(0:6),cllog(0:6)
CHARACTER (LEN=250) :: filett,filetd,filerh,chdum,check_list
CHARACTER(LEN=40) :: gt
LOGICAL :: cl_grid,cl_time,cl_vtime,cl_lev,cl_var,lverbose,lforce

! 1.2 Parametri da riga comando
check_list = ""
idp = 0
DO kp = 1,HUGE(0)
  CALL getarg(kp,chdum)
  IF (TRIM(chdum) == "") THEN
    EXIT
  ELSE IF (TRIM(chdum) == "-h") THEN
    CALL write_help
    STOP 1
  ELSE IF (chdum(1:7) == "-check=") THEN
    check_list = chdum(8:)
  ELSE 
    idp = idp + 1
    SELECT CASE (idp)
    CASE (1)
      filett = chdum
    CASE (2)
      filetd = chdum
    CASE DEFAULT
      CALL write_help
      STOP 1
    END SELECT
  ENDIF
ENDDO
IF (idp < 2) THEN
  CALL write_help
  STOP 1
ENDIF

CALL parse_check_list(check_list,cl_grid,cl_time,cl_vtime,cl_lev, &
  cl_var,ier)

! 1.3 Inizializzazioni

lverbose = .FALSE.
lforce = .FALSE.
filerh = "rh.grib"

CALL grib_open_file(iftt,filett,"r",iret)
IF (iret /= GRIB_SUCCESS) GOTO 9999
CALL grib_open_file(iftd,filetd,"r",iret)
IF (iret /= GRIB_SUCCESS) GOTO 9998
CALL grib_open_file(ifrh,filerh,"w",iret)

IF (lforce) THEN
  cllog(:) = 0
  nmiss = 0
ENDIF

!--------------------------------------------------------------------------
! 2) Ciclo sui grib

DO kg = 1,HUGE(0)
  IF(MOD(kg,100) == 0) WRITE (*,*) "Processing grib ",kg

! 2.1) Leggo il prossimo GRIB da filett e filetd
  CALL grib_new_from_file(iftt,igtt,iret)
  IF (iret == GRIB_END_OF_FILE) EXIT
  IF (iret /= GRIB_SUCCESS) GOTO 9997

  CALL grib_new_from_file(iftd,igtd,iret)
  IF (iret == GRIB_END_OF_FILE) EXIT
  IF (iret /= GRIB_SUCCESS) GOTO 9996

! 2.2) Controlli di consistenza  
  CALL check_consistency(igtt,igtd,cl_grid,cl_time,cl_vtime,cl_lev,cl_var, &
    lverbose,clret,ier)
  IF (.NOT. lforce .AND. ier /= 0) THEN
    GOTO 9995
  ELSE IF (lforce .AND. ier /= 0) THEN
    nmiss = nmiss + 1
    WHERE (clret(:) /= 0)
      cllog(:) = cllog(:) + 1
    ENDWHERE
  ENDIF

! 2.3) Alloco gli array per i campi
  CALL grib_get(igtt,"gridType",gt)
  IF (gt == "regular_ll" .OR. gt == "rotated_ll") THEN
    CALL grib_get(igtt,"numberOfPointsAlongAParallel",ni)
    CALL grib_get(igtt,"numberOfPointsAlongAMeridian",nj)
    np = ni*nj
  ELSE IF (gt == "unstructured_grid") THEN
    CALL grib_get(igtt,"numberOfDataPoints",np)
    ni = imiss
    nj = imiss
  ELSE
    CALL grib_get(igtt,"Ni",ni)
    CALL grib_get(igtt,"Nj",nj)
    np = ni*nj
  ENDIF

  IF (kg == 1) THEN
    ALLOCATE (valuestt(np),valuestd(np),valuesrh(np))
    ni_sav = ni
    nj_sav = nj
    np_sav = np
  ELSE If (ni /= ni_sav .OR. nj /= nj_sav .OR. np /= np_sav) THEN
    GOTO 9992
  ENDIF

! 2.4.1) Leggo il prossimo campo T
  CALL grib_get(igtt,"editionNumber",entt)         ! grib edition
  IF (entt == 1) THEN
    GOTO 9990
  ELSE
    CALL grib_get(igtt,"discipline",dtt)
    CALL grib_get(igtt,"parameterCategory",pctt)
    CALL grib_get(igtt,"parameterNumber",pntt)
    IF (dtt/=0 .OR. pctt/=0 .OR. pntt/=0) GOTO 9989
  ENDIF  

  CALL grib_get(igtt,"getNumberOfValues",gnov)    ! totale di punti nel grib
  CALL grib_get(igtt,"numberOfMissing",nom)       ! n.ro dati mancanti
  CALL grib_get(igtt,"numberOfCodedValues",nocv)  ! n.ro dati validi
  IF (nocv == 0) THEN
    valuestt(:) = rmiss
  ELSE
    CALL grib_set(igtt,"missingValue",rmiss)
    CALL grib_get(igtt,"values",valuestt(:))
  ENDIF
  IF (nom + nocv /= gnov .OR. &
    (nocv /= 0 .AND. nocv /= COUNT(valuestt(:) /= rmiss))) GOTO 9994

! 2.4.2) Leggo il prossimo campo Td
  CALL grib_get(igtd,"editionNumber",entd)         ! grib edition
  IF (entd == 1) THEN
    GOTO 9990
  ELSE
    CALL grib_get(igtd,"discipline",dtd)
    CALL grib_get(igtd,"parameterCategory",pctd)
    CALL grib_get(igtd,"parameterNumber",pntd)
    IF (dtd/=0 .OR. pctd/=0 .OR. pntd/=6) GOTO 9988
 ENDIF

  CALL grib_get(igtd,"getNumberOfValues",gnov)    ! totale di punti nel grib
  CALL grib_get(igtd,"numberOfMissing",nom)       ! n.ro dati mancanti
  CALL grib_get(igtd,"numberOfCodedValues",nocv)  ! n.ro dati validi
  IF (nocv == 0) THEN
    valuestd(:) = rmiss
  ELSE
    CALL grib_set(igtd,"missingValue",rmiss)
    CALL grib_get(igtd,"values",valuestd(:))
  ENDIF
  IF (nom + nocv /= gnov .OR. &
    (nocv /= 0 .AND. nocv /= COUNT(valuestd(:) /= rmiss))) GOTO 9993

  IF (entt /= entd) THEN
    GOTO 9987
  ELSE
    enout = entd
  ENDIF
  
! 2.5) Calcolo RH
  do kp = 1,np_sav
    valuesrh(kp) = fr(valuestt(kp),valuestd(kp))
  enddo

! 2.6) Scrivo output: RH
  CALL grib_clone(igtt,igrh)
  IF (.NOT. ALL(c_e(valuesrh(:)))) THEN
    IF (enout == 1) THEN
      CALL grib_set(igrh,"bitmapPresent",1)
    ELSE IF (enout == 2) THEN
      CALL grib_set(igrh,"bitMapIndicator",0)
    ENDIF
    CALL grib_set(igrh,"missingValue",rmiss)
  ENDIF
  CALL grib_set(igrh,"discipline",0)
  CALL grib_set(igrh,"parameterCategory",1)
  CALL grib_set(igrh,"parameterNumber",1)
  CALL grib_set(igrh,"values",valuesrh(:))
  CALL grib_write (igrh,ifrh)
  
! 2.7) Libero memoria
  CALL grib_release(igtt)
  CALL grib_release(igtd)
  CALL grib_release(igrh)
ENDDO

!--------------------------------------------------------------------------
! 3) Output

! Log a schermo
WRITE (*,*) "Elaborati ",kg-1," campi"
IF (lforce .AND. nmiss > 0) THEN
  WRITE (*,*) "Campi inconsistenti messi mancanti: ",nmiss
  DO k = 0,5
    IF (cllog(k) > 0) WRITE (*,*) &
      "Test ",cllab(k)," fallito ",cllog(k)," volte"
  ENDDO
ENDIF
STOP

!--------------------------------------------------------------------------

9999 CONTINUE
WRITE (*,*)  "File non trovato ",TRIM(filett)
STOP 2

9998 CONTINUE
WRITE (*,*)  "File non trovato ",TRIM(filetd)
STOP 2

9997 CONTINUE
WRITE (*,*)  "Errore leggendo ",TRIM(filett)," campo ",kg
STOP 2

9996 CONTINUE
WRITE (*,*)  "Errore leggendo ",TRIM(filetd)," campo ",kg
STOP 2

9995 CONTINUE
WRITE (*,*)  "Grib inconsistenti, campo ",kg
DO k = 0,5
  IF (clret(k) == -1) WRITE (*,*) cllab(k),": test non eseguito"
  IF (clret(k) == 0)  WRITE (*,*) cllab(k),": test superato"
  IF (clret(k) == 1)  WRITE (*,*) cllab(k),": test non passato"
ENDDO
STOP 3

9994 CONTINUE
WRITE (*,*) "Errore nelle chiavi relative ai dati mancanti, file ",TRIM(filett)
WRITE (*,*) "Dati totali (getNumberOfValues):   ",gnov
WRITE (*,*) "Dati validi (numberOfCodedValues): ",nocv
WRITE (*,*) "Dati mancanti (numberOfMissing):   ",nom
WRITE (*,*) "Dati mancanti (matrice grib):      ",COUNT(valuestt(:) /= rmiss)
STOP 4

9993 CONTINUE
WRITE (*,*) "Errore nelle chiavi relative ai dati mancanti, file ",TRIM(filetd)
WRITE (*,*) "Dati totali (getNumberOfValues):   ",gnov
WRITE (*,*) "Dati validi (numberOfCodedValues): ",nocv
WRITE (*,*) "Dati mancanti (numberOfMissing):   ",nom
WRITE (*,*) "Dati mancanti (matrice grib):      ",COUNT(valuestd(:) /= rmiss)
STOP 4

9992 CONTINUE
WRITE (*,*) "Numero di punti diverso nel campo ",kg," mi fermo"
WRITE (*,*) "Trovati (ni,nj,np) ",ni,nj,np
WRITE (*,*) "Attesi  (ni,nj,np) ",ni_sav,nj_sav,np_sav
STOP 5

9990 CONTINUE
WRITE (*,*) "grib editon 1 not yet implemented ",kg
STOP 6

9989 CONTINUE
WRITE (*,*) "Not Temperature ",kg
STOP 6

9988 CONTINUE
WRITE (*,*) "Not a Dew Point ",kg
STOP 6

9987 CONTINUE
WRITE (*,*) "Differen edition number for T and Td ",kg
STOP 6

END PROGRAM grib_ttd2rh

!$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
! from: libsim/termolib/termolib.f90

real function FR (T,TD )

! Calcola l'umidita` relativa  secondo la formula: 
!
!    FR  =  ( ESAT(TD)/ESAT(T) ) * 100. 
! 
!    Dove : ESAT()  e` una funzione che calcola la Pressione di vapor saturo 
!           TD      e` la Temperatura dell' aria      (K.) 
!           T       e` la Temperatura di rugiada      (K.) 
! 
!    Uso :   x = FR (T,TD) 
! 
!    Input : 
!    T      Real   Temperatura aria                   (K.) 
!    TD     Real   Temperatura di rugiada             (K.) 
! 
!    Output :  
!    FR     Real   Umidita` relativa                  (%) 
!    FR = rmiss   Se non e' possibile calcolarla. 
!---------------------------------------------------------------------------
  USE missing_values
  
  real,intent(in)::t,td                      
  
  if( c_e(t) .and. c_e(td) )then
      
    FR  =  100.*( ESAT(td)/ESAT(t) )
      
  else

    FR=rmiss

  end if

  return
end function FR

!$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
! from: libsim/termolib/termolib.f90, libsim/base/phys_const.f90
!
!> Compute saturated water vapour pressure as a function of temperature.
!! Use the Tetens formula according to Murray 1967, J.Appl.Meteor, pp
!! 203-204 except \a t0c being 273.15 and not 273.16. The result is in
!! hPa.

REAL FUNCTION esat(t)
USE missing_values
IMPLICIT NONE

REAL,INTENT(in) :: t !< Temperature in K

! coefficents for Tetens formula, from Murray, 1967, J.Appl.Meteor.
REAL,PARAMETER :: tetens_aw = 17.2694 !< a coefficient over water
REAL,PARAMETER :: tetens_bw = 35.86 !< b coefficient over water (K)
REAL,PARAMETER :: tetens_ai = 21.8746 !< a coefficient over ice
REAL,PARAMETER :: tetens_bi = 7.66 !< b coefficient over ice (K)
REAL,PARAMETER :: tetens_e0_hpa = 6.1078 !< saturated water vapour pressure at 0C in hPa
REAL,PARAMETER :: t0c = 273.15  !< 0 gradi celsius in kelvin

IF (c_e(t)) THEN
  IF (t < 8.) THEN ! avoid NaN
    ESAT = rmiss
  ELSE
    IF (t > t0c) THEN ! over water
      esat = tetens_e0_hpa*EXP(tetens_aw*(t - t0c)/(t - tetens_bw))
    ELSE ! over ice
      esat = tetens_e0_hpa*EXP(tetens_ai*(t - t0c)/(t - tetens_bi))
    ENDIF
  ENDIF
ELSE
  ESAT = rmiss
ENDIF

END FUNCTION esat

!$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$

SUBROUTINE parse_check_list(check_list,cl_grid,cl_time,cl_vtime,cl_lev, &
  cl_var,ier)
!
! Interpreta la check-list da riga comando
!
IMPLICIT NONE

CHARACTER (LEN=250), INTENT(IN) :: check_list
LOGICAL, INTENT(OUT) :: cl_grid,cl_time,cl_vtime,cl_lev,cl_var
INTEGER, INTENT(OUT) :: ier

INTEGER :: p1,p2,pp
LOGICAL :: lexit

!--------------------------------------------------------------------------

cl_grid  = .FALSE.
cl_time  = .FALSE.
cl_vtime = .FALSE.
cl_lev   = .FALSE.
cl_var   = .FALSE.

ier = 0
p1 = 0
lexit = .FALSE.
DO
  pp = INDEX(check_list(p1+1:),",")
  IF (pp == 0) THEN
    p2 = LEN(TRIM(check_list(p1+1:))) + p1 + 1
    lexit = .TRUE.
  ELSE
    p2 = pp + p1
  ENDIF

  SELECT CASE (check_list(p1+1:p2-1))
  CASE("all")
    cl_grid  = .TRUE.
    cl_time  = .TRUE.
    cl_lev   = .TRUE.
    cl_var   = .TRUE.
  CASE("grid")
    cl_grid  = .TRUE.
  CASE("vtime")
    cl_vtime = .TRUE.
  CASE("time")
    cl_time  = .TRUE.
  CASE("lev")
    cl_lev   = .TRUE.
  CASE("var")
    cl_var   = .TRUE.
  CASE("nil")
    cl_grid  = .FALSE.
    cl_vtime = .FALSE.
    cl_time  = .FALSE.
    cl_lev   = .FALSE.
    cl_var   = .FALSE.
  CASE DEFAULT
    ier = 1
    RETURN
  END SELECT
  p1 = p2

  IF (lexit) EXIT
ENDDO

RETURN
END SUBROUTINE parse_check_list

!$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$

SUBROUTINE write_help
! Scrive a schermo l'help del programma

!            123456789012345678901234567890123456789012345678901234567890123456789012345
WRITE (*,*) "Uso: grib_ttd2rh fileT fileTd [-check=check_list]"
WRITE (*,*) ""
WRITE (*,*) "fileT,fileTd : files da cui leggere i dati (contengono uno o piu' GRIB)"
WRITE (*,*) "  scrive il file: rh.grib (con le chiavi come il primo campo di fileT)"
WRITE (*,*) ""
WRITE (*,*) "check_list  : definisce gli elementi che devono essere uguali in due grib"
WRITE (*,*) "              corrispondenti di fileT e fileTd. Possono essere specificate"
WRITE (*,*) "              piu' chiavi, sperate da virgole."
WRITE (*,*) "    [default] : grid,time,lev"
WRITE (*,*) "    all       : grid,time,lev,var"
WRITE (*,*) "    grid      : grigliato"
WRITE (*,*) "    vtime     : verification time"
WRITE (*,*) "    time      : reference time e timerange"
WRITE (*,*) "    lev       : livello"
WRITE (*,*) "    var       : parametro"
WRITE (*,*) "    nil       : solo la forma della griglia (nx-ny, oppure np)"
WRITE (*,*) ""
RETURN
END SUBROUTINE write_help

!$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$

