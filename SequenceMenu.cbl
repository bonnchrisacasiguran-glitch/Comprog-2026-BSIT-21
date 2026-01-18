      *****************************************************************
      * Author:   Casiguran, Bonn Chris A.
      * Date:     --
      * Purpose:  Sequence Main Menu
      * Tectonics: cobc
      *****************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SequenceMenu.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SEQ-FILE ASSIGN TO "Sequence.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS FILE-STAT.

       DATA DIVISION.
       FILE SECTION.
       FD  SEQ-FILE.
       01  SEQ-LINES PIC X(150).

       WORKING-STORAGE SECTION.

      *> SYSTEM VARIABLES
       01  MAIN-M-CHOICE      PIC S99.
       01  GETCH              PIC X.
       01  PROG-ID            PIC Z(10).
       01  FILE-STAT          PIC XX VALUE SPACES.
       01  TEMP-LINE          PIC X(150).

      *> SEQUENCE #2 VARIABLES
       01  Seq_2A             PIC 9(4).
       01  Seq_2B             PIC 9(4).
       01  Seq_2C             PIC 9(4).
       01  Seq_2Abef          PIC ZZZZZ.
       01  Seq_2Bbef          PIC ZZZZZ.
       01  Seq_2Aaft          PIC ZZZZZ.
       01  Seq_2Baft          PIC ZZZZZ.

      *> SEQUENCE #3 VARIABLES
       01  Seq_3num1          PIC 9(9).
       01  Seq_3num2          PIC 9(9).
       01  Seq_3num1P         PIC Z(9).
       01  Seq_3num2P         PIC Z(9).
       01  Seq_3numSum        PIC +ZZZZZZZ9.
       01  Seq_3numDiff       PIC +ZZZZZZZ9.
       01  Seq_3numProd       PIC +ZZZZZZZ9.
       01  Seq_3numQuo        PIC +ZZZZZZZ9.

      *> SEQUENCE #4 VARIABLES
       01  Seq_4Fah           PIC S9(4).
       01  Seq_4Cel           PIC S9(4).
       01  Seq_4CelOut        PIC Z(5).
       01  Seq_4FahOut        PIC Z(5).

      *> SEQUENCE #5 VARIABLES
       01  Seq_5SName         PIC X(64).
       01  Seq_5SNumber       PIC X(11).
       01  Seq_5UnitSold      PIC S9(4).
       01  Seq_5UnitPrice     PIC S9(4).
       01  Seq_5UnitSoldP     PIC Z(4).
       01  Seq_5UnitPriceP    PIC Z(4).
       01  Seq_5TotalSales    PIC S9(4).
       01  Seq_5TotalSalesP   PIC Z(6).99.

      *> SEQUENCE #6 VARIABLES
       01  Seq_6Prelim        PIC 9(3).
       01  Seq_6MidTerm       PIC 9(3).
       01  Seq_6Finals        PIC 9(3).
       01  Seq_6PrelimP       PIC Z(3).
       01  Seq_6MidTermP      PIC Z(3).
       01  Seq_6FinalsP       PIC Z(3).
       01  Seq_6Average       PIC ZZZZZ.99.

      *> SEQUENCE #7 VARIABLES
       01  Seq_7Num1          PIC 9(5).
       01  Seq_7Num1P         PIC Z(5).
       01  Seq_7Square        PIC Z(5).
       01  Seq_7Cube          PIC Z(5).

      *> SEQUENCE #8 VARIABLES
       01  Seq_8Length        PIC 9(5).
       01  Seq_8Width         PIC 9(5).
       01  Seq_8LengthP       PIC Z(5).
       01  Seq_8WidthP        PIC Z(5).
       01  Seq_8Area          PIC Z(5).
       01  Seq_8Perimi        PIC Z(5).

      *> SEQUENCE #9 VARIABLES
       01  Seq_9Diameter      PIC 9(5)V99.
       01  Seq_9DiameterP     PIC Z(5)V99.
       01  Seq_9Area          PIC S9(5)V99.
       01  Seq_9AreaP         PIC Z(5)9.99.
       01  Circumference      PIC S9(5).
       01  CircumferenceP     PIC Z(5).99.
       01  PI                 PIC 9(5)V99 VALUE 3.14.

      *> SEQUENCE #10 VARIABLES
       01  Seq_10Base         PIC S9(5)V99.
       01  Seq_10Height       PIC S9(5)V99.
       01  Seq_10Side1        PIC S9(5)V99.
       01  Seq_10Side2        PIC S9(5)V99.
       01  Seq_10Area         PIC S9(5)V99.
       01  Perimeter1         PIC S9(5)V99.
       01  Seq_10BaseP        PIC Z(5).
       01  Seq_10HeightP      PIC Z(5).
       01  Seq_10Side1P       PIC Z(5).
       01  Seq_10Side2P       PIC Z(5).
       01  Seq_10AreaP        PIC Z(5)9.99.
       01  Seq_10Perimeter1P  PIC Z(5)9.99.

       PROCEDURE DIVISION.
       CHECK-DATABASE.
           OPEN INPUT SEQ-FILE
           IF FILE-STAT = "35"
               OPEN OUTPUT SEQ-FILE
               MOVE "BONN CHRIS A. CASIGURAN|BSIT 2-1|SEQUENCE"
                   TO SEQ-LINES
               WRITE SEQ-LINES
               CLOSE SEQ-FILE
               MOVE "00" TO FILE-STAT
           ELSE
               READ SEQ-FILE
                   AT END
                       CLOSE SEQ-FILE
                       OPEN OUTPUT SEQ-FILE
                       MOVE "BONN CHRIS A. CASIGURAN|BSIT 2-1|SEQUENCE"
                           TO SEQ-LINES
                       WRITE SEQ-LINES
                       CLOSE SEQ-FILE
                   NOT AT END
                       CLOSE SEQ-FILE
               END-READ
           END-IF.

      *****************************************************************
      * REUSABLE PARAGRAPH - WRITE TEMP LINE TO FILE
      *****************************************************************
       WRITE-TEMP-LINE.
           OPEN EXTEND SEQ-FILE
           IF FILE-STAT NOT = "00"
               DISPLAY "Error opening file. Status: " FILE-STAT
           ELSE
               WRITE SEQ-LINES FROM TEMP-LINE
               DISPLAY "Data saved: " TEMP-LINE
           END-IF
           CLOSE SEQ-FILE.

      *****************************************************************
      * MAIN MENU LOOP
      *****************************************************************
       MAIN-PROCEDURE.
           PERFORM UNTIL MAIN-M-CHOICE = 11
               PERFORM CHECK-DATABASE
               DISPLAY X"1B" & "[2J" & X"1B" & "[H"
               DISPLAY "======================================"
               DISPLAY "=     S E Q U E N C E - M E N U      ="
               DISPLAY "======================================"
               DISPLAY "01. Print Your Name Five Times"
               DISPLAY "02. Swap Values"
               DISPLAY "03. Sum, Difference, Product, Quotient"
               DISPLAY "04. Celsius To Fahrenheit"
               DISPLAY "05. Print Total Sales"
               DISPLAY "06. Average Calculator"
               DISPLAY "07. Square and Cube of a Number"
               DISPLAY "08. Area and Perimeter of a Rectangle"
               DISPLAY "09. Area and Circumference of a Circle"
               DISPLAY "10. Area and Perimeter of a Triangle"
               DISPLAY "11. Exit"
               DISPLAY "--------------------------------------"
               DISPLAY "By: Casiguran, Bonn Chris A. BSIT 2-1"
               DISPLAY "--------------------------------------"
               DISPLAY "Enter Your Choice: " WITH NO ADVANCING
               ACCEPT MAIN-M-CHOICE

               MOVE SPACES TO TEMP-LINE
               IF MAIN-M-CHOICE LESS 11 AND GREATER 0
                   DISPLAY X"1B" & "[2J" & X"1B" & "[H"
               END-IF

               MOVE MAIN-M-CHOICE TO PROG-ID

               EVALUATE MAIN-M-CHOICE
                   WHEN 1  PERFORM SEQ1
                   WHEN 2  PERFORM SEQ2
                   WHEN 3  PERFORM SEQ3
                   WHEN 4  PERFORM SEQ4
                   WHEN 5  PERFORM SEQ5
                   WHEN 6  PERFORM SEQ6
                   WHEN 7  PERFORM SEQ7
                   WHEN 8  PERFORM SEQ8
                   WHEN 9  PERFORM SEQ9
                   WHEN 10 PERFORM SEQ10
                   WHEN 11 STOP RUN
               END-EVALUATE

               IF MAIN-M-CHOICE LESS 11 AND GREATER 0
                   ACCEPT GETCH
               END-IF
           END-PERFORM.

      *****************************************************************
      * SEQUENCE 1 - Print Name 5 Times
      *****************************************************************
       SEQ1.
           DISPLAY "01. Print Your Name Five Times"
           DISPLAY "------------------------------"
           DISPLAY "BONN CHRIS"
           DISPLAY "BONN CHRIS"
           DISPLAY "BONN CHRIS"
           DISPLAY "BONN CHRIS"
           DISPLAY "BONN CHRIS".


           STRING "SEQUENCE-"  FUNCTION TRIM(PROG-ID)
           "|OUTPUT: BONN CHRIS x5 "
           " BONN CHRIS "
           " BONN CHRIS "
           " BONN CHRIS "
           " BONN CHRIS "
           " BONN CHRIS "
           INTO TEMP-LINE
           PERFORM WRITE-TEMP-LINE.

      *****************************************************************
      * SEQUENCE 2 - Swap Values
      *****************************************************************
       SEQ2.
           MOVE 5 TO Seq_2A
           MOVE 10 TO Seq_2B

           DISPLAY "02. Swap Values"
           DISPLAY "---------------"

           MOVE Seq_2A TO Seq_2Abef
           MOVE Seq_2B TO Seq_2Bbef

           MOVE Seq_2A TO Seq_2C
           MOVE Seq_2B TO Seq_2A
           MOVE Seq_2C TO Seq_2B

           MOVE Seq_2A TO Seq_2Aaft
           MOVE Seq_2B TO Seq_2Baft

           STRING "SEQUENCE-" FUNCTION TRIM(PROG-ID)
           "|Before Switch: A=" FUNCTION TRIM(Seq_2Abef)
           " B=" FUNCTION TRIM(Seq_2Bbef)
           "|After Switch: A=" FUNCTION TRIM(Seq_2Aaft)
           " B=" FUNCTION TRIM(Seq_2Baft)
           INTO TEMP-LINE
           PERFORM WRITE-TEMP-LINE.

      *****************************************************************
      * SEQUENCE 3 - Arithmetic Operations
      *****************************************************************
       SEQ3.
           DISPLAY "03. Sum, Difference, Product, Quotient"
           DISPLAY "--------------------------------------"

           DISPLAY "Input Num1: " WITH NO ADVANCING
               ACCEPT Seq_3num1
           DISPLAY "Input Num2: " WITH NO ADVANCING
               ACCEPT Seq_3num2

           MOVE Seq_3num1 TO Seq_3num1P
           MOVE Seq_3num2 TO Seq_3num2P

           COMPUTE Seq_3numSum = Seq_3num1 + Seq_3num2
           SUBTRACT Seq_3num2 FROM Seq_3num1 GIVING Seq_3numDiff
           MULTIPLY Seq_3num1 BY Seq_3num2 GIVING Seq_3numProd
           DIVIDE Seq_3num1 BY Seq_3num2 GIVING Seq_3numQuo

           STRING "SEQUENCE-" FUNCTION TRIM(PROG-ID)
           "|Num1=" FUNCTION TRIM(Seq_3num1P)
           "|Num2=" FUNCTION TRIM(Seq_3num2P)
           "|Sum="  FUNCTION TRIM(Seq_3numSum)
           "|Diff=" FUNCTION TRIM(Seq_3numDiff)
           "|Prod=" FUNCTION TRIM(Seq_3numProd)
           "|Quo=" FUNCTION TRIM(Seq_3numQuo)
           INTO TEMP-LINE
           PERFORM WRITE-TEMP-LINE.

      *****************************************************************
      * SEQUENCE 4 - Celsius to Fahrenheit
      *****************************************************************
       SEQ4.
           DISPLAY "04. Celsius To Fahrenheit"
           DISPLAY "-------------------------"
           DISPLAY "Input Celsius: " WITH NO ADVANCING
               ACCEPT Seq_4Cel

           MOVE Seq_4Cel TO Seq_4CelOut
           COMPUTE Seq_4Fah = (Seq_4Cel * 1.8) + 32
           MOVE Seq_4Fah TO Seq_4FahOut

           STRING "SEQUENCE-" FUNCTION TRIM(PROG-ID)
           "|Celsius=" FUNCTION TRIM(Seq_4CelOut)
           "|Fahrenheit=" FUNCTION TRIM(Seq_4FahOut)
           INTO TEMP-LINE
           PERFORM WRITE-TEMP-LINE.

      *****************************************************************
      * SEQUENCE 5 - Total Sales
      *****************************************************************
       SEQ5.
           DISPLAY "05. Print Total Sales"
           DISPLAY "---------------------"

           DISPLAY "Input Name: " WITH NO ADVANCING
               ACCEPT Seq_5SName
           DISPLAY "Input Number: " WITH NO ADVANCING
               ACCEPT Seq_5SNumber
           DISPLAY "Input Unit Price: " WITH NO ADVANCING
               ACCEPT Seq_5UnitPrice
           DISPLAY "Input Unit Sold: " WITH NO ADVANCING
               ACCEPT Seq_5UnitSold

           MULTIPLY Seq_5UnitPrice BY Seq_5UnitSold
               GIVING Seq_5TotalSales

           MOVE Seq_5UnitSold TO Seq_5UnitSoldP
           MOVE Seq_5UnitPrice TO Seq_5UnitPriceP
           MOVE Seq_5TotalSales TO Seq_5TotalSalesP

           STRING "SEQUENCE-" FUNCTION TRIM(PROG-ID)
           "|Name=" FUNCTION TRIM(Seq_5SName)
           "|Number=" FUNCTION TRIM(Seq_5SNumber)
           "|Unit Price=" FUNCTION TRIM(Seq_5UnitPriceP)
           "|Unit Sold=" FUNCTION TRIM(Seq_5UnitSoldP)
           "|Total Sales=" FUNCTION TRIM(Seq_5TotalSalesP)
           INTO TEMP-LINE
           PERFORM WRITE-TEMP-LINE.

      *****************************************************************
      * SEQUENCE 6 - Average Calculator
      *****************************************************************
       SEQ6.
           DISPLAY "06. Average Calculator"
           DISPLAY "----------------------"

           DISPLAY "Input Prelim: " WITH NO ADVANCING
               ACCEPT Seq_6Prelim
           DISPLAY "Input Midterm: " WITH NO ADVANCING
               ACCEPT Seq_6MidTerm
           DISPLAY "Input Finals: " WITH NO ADVANCING
               ACCEPT Seq_6Finals

           MOVE Seq_6Prelim TO Seq_6PrelimP
           MOVE Seq_6MidTerm TO Seq_6MidTermP
           MOVE Seq_6Finals TO Seq_6FinalsP

           COMPUTE Seq_6Average =
               (Seq_6Prelim + Seq_6MidTerm + Seq_6Finals) / 3

           STRING "SEQUENCE-" FUNCTION TRIM(PROG-ID)
           "|Prelim=" FUNCTION TRIM(Seq_6PrelimP)
           "|Midterm=" FUNCTION TRIM(Seq_6MidTermP)
           "|Finals=" FUNCTION TRIM(Seq_6FinalsP)
           "|Average=" FUNCTION TRIM(Seq_6Average)
           INTO TEMP-LINE
           PERFORM WRITE-TEMP-LINE.

      *****************************************************************
      * SEQUENCE 7 - Square and Cube
      *****************************************************************
       SEQ7.
           DISPLAY "07. Square and Cube of a Number"
           DISPLAY "-------------------------------"

           DISPLAY "Input Number: " WITH NO ADVANCING
               ACCEPT Seq_7Num1

           MOVE Seq_7Num1 TO Seq_7Num1P
           COMPUTE Seq_7Square = Seq_7Num1 * Seq_7Num1
           COMPUTE Seq_7Cube = Seq_7Num1 * Seq_7Num1 * Seq_7Num1

           STRING "SEQUENCE-" FUNCTION TRIM(PROG-ID)
           "|Number=" FUNCTION TRIM(Seq_7Num1P)
           "|Square=" FUNCTION TRIM(Seq_7Square)
           "|Cube=" FUNCTION TRIM(Seq_7Cube)
           INTO TEMP-LINE
           PERFORM WRITE-TEMP-LINE.

      *****************************************************************
      * SEQUENCE 8 - Rectangle Area & Perimeter
      *****************************************************************
       SEQ8.
           DISPLAY "08. Area and Perimeter of a Rectangle"
           DISPLAY "-------------------------------------"

           DISPLAY "Input Length: " WITH NO ADVANCING
               ACCEPT Seq_8Length
           DISPLAY "Input Width: " WITH NO ADVANCING
               ACCEPT Seq_8Width

           MOVE Seq_8Length TO Seq_8LengthP
           MOVE Seq_8Width TO Seq_8WidthP

           COMPUTE Seq_8Area = Seq_8Length * Seq_8Width
           COMPUTE Seq_8Perimi = (Seq_8Length + Seq_8Width) * 2

           STRING "SEQUENCE-" FUNCTION TRIM(PROG-ID)
           "|Length=" FUNCTION TRIM(Seq_8LengthP)
           "|Width=" FUNCTION TRIM(Seq_8WidthP)
           "|Area=" FUNCTION TRIM(Seq_8Area)
           "|Perimeter=" FUNCTION TRIM(Seq_8Perimi)
           INTO TEMP-LINE
           PERFORM WRITE-TEMP-LINE.

      *****************************************************************
      * SEQUENCE 9 - Circle Area & Circumference
      *****************************************************************
       SEQ9.
           DISPLAY "09. Area and Circumference of a Circle"
           DISPLAY "--------------------------------------"

           DISPLAY "Input Diameter: " WITH NO ADVANCING
               ACCEPT Seq_9Diameter

           MOVE Seq_9Diameter TO Seq_9DiameterP

           COMPUTE Seq_9Area = 0.25 * PI *
           (Seq_9Diameter * Seq_9Diameter)
           COMPUTE Circumference = PI * Seq_9Diameter

           MOVE Seq_9Area TO Seq_9AreaP
           MOVE Circumference TO CircumferenceP

           STRING "SEQUENCE-" FUNCTION TRIM(PROG-ID)
           "|Diameter=" FUNCTION TRIM(Seq_9DiameterP)
           "|Area=" FUNCTION TRIM(Seq_9AreaP)
           "|Circumference=" FUNCTION TRIM(CircumferenceP)
           INTO TEMP-LINE
           PERFORM WRITE-TEMP-LINE.

      *****************************************************************
      * SEQUENCE 10 - Triangle Area & Perimeter
      *****************************************************************
       SEQ10.
           DISPLAY "10. Area and Perimeter of a Triangle"
           DISPLAY "------------------------------------"

           DISPLAY "Input Base: " WITH NO ADVANCING
               ACCEPT Seq_10Base
           DISPLAY "Input Height: " WITH NO ADVANCING
               ACCEPT Seq_10Height
           DISPLAY "Input Side1: " WITH NO ADVANCING
               ACCEPT Seq_10Side1
           DISPLAY "Input Side2: " WITH NO ADVANCING
               ACCEPT Seq_10Side2

           MOVE Seq_10Base TO Seq_10BaseP
           MOVE Seq_10Height TO Seq_10HeightP
           MOVE Seq_10Side1 TO Seq_10Side1P
           MOVE Seq_10Side2 TO Seq_10Side2P

           COMPUTE Seq_10Area = 0.5 * Seq_10Base * Seq_10Height
           COMPUTE Perimeter1 = Seq_10Base + Seq_10Side1 + Seq_10Side2

           MOVE Seq_10Area TO Seq_10AreaP
           MOVE Perimeter1 TO Seq_10Perimeter1P

           STRING "SEQUENCE-" FUNCTION TRIM(PROG-ID)
           "|Base=" FUNCTION TRIM(Seq_10BaseP)
           "|Height=" FUNCTION TRIM(Seq_10HeightP)
           "|Side1=" FUNCTION TRIM(Seq_10Side1P)
           "|Side2=" FUNCTION TRIM(Seq_10Side2P)
           "|Area=" FUNCTION TRIM(Seq_10AreaP)
           "|Perimeter=" FUNCTION TRIM(Seq_10Perimeter1P)
           INTO TEMP-LINE
           PERFORM WRITE-TEMP-LINE.

           STOP RUN.
