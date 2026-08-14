       IDENTIFICATION DIVISION.
       PROGRAM-ID. HELLOWORLD.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
           FILE-CONTROL.
           SELECT EMPLOYEE-FILE1 ASSIGN TO 'empdata1.dat'
           FILE STATUS IS WS-FILE-STATUS1
           ORGANIZATION IS SEQUENTIAL.

           SELECT EMPLOYEE-FILE2 ASSIGN TO 'empdata2.dat'
           FILE STATUS IS WS-FILE-STATUS2
           ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
           FD EMPLOYEE-FILE1.
               01 EMPLOYEE-RECORD1.
                   05 EMPLOYEE-ID1 PIC 9(5).
                   05 EMPLOYEE-NAME1 PIC X(20).
                   05 EMPLOYEE-AGE1 PIC 99.
                   05 EMPLOYEE-GENDER1 PIC X(6).
                   05 EMPLOYEE-MOBILE1 PIC 9(12).
                   05 EMPLOYEE-LOCATION1 PIC X(10).

           FD EMPLOYEE-FILE2.
               01 EMPLOYEE-RECORD2.
                   05 EMPLOYEE-ID2 PIC 9(5).
                   05 FILLER PIC X(1) VALUE SPACE.
                   05 EMPLOYEE-NAME2 PIC X(20).
                   05 FILLER PIC X(1) VALUE SPACE.
                   05 EMPLOYEE-AGE2 PIC 99.
                   05 FILLER PIC X(1) VALUE SPACE.
                   05 EMPLOYEE-GENDER2 PIC X(6).
                   05 FILLER PIC X(1) VALUE SPACE.
                   05 EMPLOYEE-MOBILE2 PIC 9(12).
                   05 FILLER PIC X(1) VALUE SPACE.
                   05 EMPLOYEE-LOCATION2 PIC X(10).
      

       WORKING-STORAGE SECTION.
               01 WS-FILE-STATUS1 PIC XX.
               01 WS-FILE-STATUS2 PIC XX.
               01 WS-EOF PIC X VALUE 'N'.

       PROCEDURE DIVISION.
           100-START.
               PERFORM 200-OPEN-FILES
               PERFORM UNTIL WS-EOF = 'Y'
                   READ EMPLOYEE-FILE1
                       AT END
                           MOVE 'Y' TO WS-EOF
                       NOT AT END
                       INITIALIZE EMPLOYEE-RECORD2
                       MOVE EMPLOYEE-ID1 TO EMPLOYEE-ID2(1:5)
                       MOVE EMPLOYEE-NAME1 TO EMPLOYEE-NAME2(7:10)
                       MOVE EMPLOYEE-AGE1 TO EMPLOYEE-AGE2(18:2)
                       MOVE EMPLOYEE-GENDER1 TO EMPLOYEE-GENDER2(21:6)
                       MOVE EMPLOYEE-MOBILE1 TO EMPLOYEE-MOBILE2(28:12)
                   MOVE EMPLOYEE-LOCATION1 TO EMPLOYEE-LOCATION2(41:10)    
                       WRITE EMPLOYEE-RECORD2
                   END-READ
               END-PERFORM
               PERFORM 300-CLOSE-FILES
               STOP RUN.

           200-OPEN-FILES.
               OPEN INPUT EMPLOYEE-FILE1
               OPEN OUTPUT EMPLOYEE-FILE2
           IF WS-FILE-STATUS1 NOT = '00' OR WS-FILE-STATUS2 NOT = '00'
                   DISPLAY 'ERROR OPENING FILES'
                   STOP RUN
               END-IF.

           300-CLOSE-FILES.
               CLOSE EMPLOYEE-FILE1
               CLOSE EMPLOYEE-FILE2.