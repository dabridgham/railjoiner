# Heights and grades

Track can climb and fall, in the module and part editors. Layouts need no
heights: Free-moN endplates all meet at one height.

## Heights are railhead heights

Heights are of the railhead, measured from the standard's 50 inches above
the floor. Track at the standard height is at 0, and level track needs
nothing set at all.

## Setting them

Select something, and press **Shift-L**:

- **a point of track**: a height there, shown beside it as `el 1.5 in`;
- **a straight or curve of track**: its grade, shown as a percentage
  beside it, with an arrow pointing uphill. Type a minus sign to turn it
  round.

They are set and changed as dimensions are: a box opens for the value,
and a double-click changes it later. One that what is already set
settles comes in driven, in parentheses.

A piece of track split by a turnout gives a grade set on it to both
halves.

Select a point or a piece of track, and the panel shows its heights and
grade. Select a placed part, and it shows the height at each of its ends
and the grade of its steepest route; heights not set are shown beside
its ends, in parentheses.

## Between what is set

Grades run evenly between the heights and grades set. Where tracks divide
at a turnout, each route carries on at the grade it came in on, until a
height or grade further on says otherwise. A grade set on the diverging
route starts at the points and leaves the through route as it was: a spur
can climb away from a level main. A dead end carries on as it
came.

A height set is a firm point: the grade is not carried through it, so a
climb beyond it never pulls the track behind it up or down.

Endplates stand at 0 unless given a height, and an endplate's short lead
is held level unless set otherwise.

## Track coloured by grade

Once any height or grade is set, track is coloured by its grade, whichever
way it runs:

- level track as usual;
- a climb in green, turning amber towards the standard's 2%;
- red past 2%.

![A spur at 3%, climbing from the points; the main stays level](images/ref-grade.png)

A placed part's track is coloured too. **Settings** can turn the colours
off. A picture exported for sharing leaves them out.

## Checks

Heights add to the [module's checks](modules.md#checks):

- a grade over 2%, the standard's limit for main line;
- track at an endplate not level for 4 inches;
- an endplate's tracks at different heights;
- endplates whose heights are not a multiple of 3/4 inch apart;
- railhead more than 62 inches from the floor;
- heights set that cannot all hold;
- too little room where track passes over track.

## Track over track

Where two tracks cross more than 0.05 inch apart in height, they do not
meet in a diamond. The upper track is drawn on top, on a deck, with the
lower running beneath. The crossing shows how far the upper railhead is
above the lower, and the clearance under the bridge.

The clearance is that height less the **bridge depth**, from the bridge's
railhead to its underside. Set it for the module in the module panel; it
is 0.25 inch unless set. A part can carry its own bridge depth, used
wherever that part carries the upper track. The clearance is checked
against NMRA RP-7.1's figure for N scale, modern era: 1.73 inches.

## XTrackCAD

Heights go to XTrackCAD with every end of track, and come back from it.
Imported heights become heights in the sketch when the track is made
editable.
