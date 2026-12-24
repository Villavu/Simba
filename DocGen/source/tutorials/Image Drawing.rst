#############
Image Drawing
#############

Every image has a :code:`Canvas` to draw on it with.

Set how to draw first, such as the color, then draw. The settings stay until they are changed.

.. code-block::

  var
    Img: TImage;
  begin
    Img := new TImage(300, 200);
    Img.Fill(Colors.WHITE);

    Img.Canvas.DrawColor := Colors.RED;
    Img.Canvas.DrawLine([20, 20], [280, 20]);

    Img.Canvas.DrawColor := Colors.BLUE;
    Img.Canvas.DrawThickness := 3;
    Img.Canvas.DrawBox([20, 40, 130, 130]);

    Img.Canvas.DrawColor := Colors.GREEN;
    Img.Canvas.DrawFilled := True;
    Img.Canvas.DrawCircle([215, 85], 45);

    Img.Canvas.DrawColor := Colors.BLACK;
    Img.Canvas.FontSize := 20;
    Img.Canvas.DrawText('Hello', [20, 150]);

    Img.Show();
  end;

.. image:: ../../images/image_drawing.png

To draw on a picture of the target, use :code:`Img := Target.GetImage()` instead of making a new image.

See the :doc:`API </api/Canvas>` for everything a canvas can do.

----

Options
"""""""

- :code:`DrawColor` is the color.
- :code:`DrawThickness` is the width of lines and edges. 1 by default.
- :code:`DrawAntialiasing` smooths the edges. Off by default.
- :code:`DrawFeather` is how soft the smoothed edges are, more so on thick lines. 1 by default.
- :code:`DrawFilled` fills the shape, instead of only drawing its edge. Off by default.
- :code:`DrawAlpha` is how solid the color is, from 0 (invisible) to 255 (solid). 255 by default.

This draws the same circle, changing one more option each time:

.. code-block::

  Img := new TImage(600, 100);
  Img.Fill(Colors.WHITE);

  Img.Canvas.DrawColor := Colors.RED;
  Img.Canvas.DrawCircle([50, 50], 35);

  Img.Canvas.DrawThickness := 5;
  Img.Canvas.DrawCircle([150, 50], 35);

  Img.Canvas.DrawAntialiasing := True;
  Img.Canvas.DrawCircle([250, 50], 35);

  Img.Canvas.DrawFeather := 3;
  Img.Canvas.DrawCircle([350, 50], 35);

  Img.Canvas.DrawFilled := True;
  Img.Canvas.DrawCircle([450, 50], 35);

  Img.Canvas.DrawAlpha := 100;
  Img.Canvas.DrawCircle([550, 50], 35);

.. image:: ../../images/image_drawing_options.png

----

Shapes
""""""

.. code-block::

  Img := new TImage(600, 200);
  Img.Fill(Colors.WHITE);
  Img.Canvas.DrawColor := Colors.BLUE;
  Img.Canvas.DrawThickness := 3;
  Img.Canvas.DrawAntialiasing := True;

  Img.Canvas.DrawLine([20, 80], [130, 20]);
  Img.Canvas.DrawCrosshairs([225, 50], 30);
  Img.Canvas.DrawCross([375, 50], 30);
  Img.Canvas.DrawBox([470, 20, 580, 80]);

  Img.Canvas.DrawCircle([75, 150], 35);
  Img.Canvas.DrawEllipse([225, 150], 55, 30);
  Img.Canvas.DrawPolygon([[375, 115], [410, 180], [340, 180]]);
  Img.Canvas.DrawQuad([[490, 120], [580, 130], [560, 180], [470, 170]]);

.. image:: ../../images/image_drawing_shapes.png

:code:`DrawTPA` draws each point of a :code:`TPointArray`.

----

Inverted shapes
"""""""""""""""

:code:`DrawBoxInverted`, :code:`DrawCircleInverted`, :code:`DrawEllipseInverted`, :code:`DrawPolygonInverted` and :code:`DrawQuadInverted` fill everything outside of the shape.

.. code-block::

  Img := new TImage(300, 100);
  Img.Fill(Colors.WHITE);
  Img.Canvas.DrawColor := Colors.BLUE;
  Img.Canvas.DrawAntialiasing := True;

  Img.Canvas.DrawEllipseInverted([150, 50], 100, 35);

.. image:: ../../images/image_drawing_inverted.png

----

Arrays
""""""

:code:`DrawATPA`, :code:`DrawBoxArray`, :code:`DrawCircleArray`, :code:`DrawCrossArray`, :code:`DrawPolygonArray` and :code:`DrawQuadArray` draw many at once.

With a :code:`DrawColor` of :code:`-1`, which is the default, each gets its own color.

.. code-block::

  Img := new TImage(300, 100);
  Img.Fill(Colors.WHITE);
  Img.Canvas.DrawColor := -1;
  Img.Canvas.DrawFilled := True;
  Img.Canvas.DrawAntialiasing := True;

  Img.Canvas.DrawCircleArray([[50, 50], [100, 50], [150, 50], [200, 50], [250, 50]], 20);

.. image:: ../../images/image_drawing_arrays.png

----

Text
""""

Text uses :code:`DrawColor` too, and has options of its own: :code:`FontName`, :code:`FontSize`, :code:`FontAntialiasing`, :code:`FontBold`, :code:`FontItalic` and :code:`FontUnderline`.

.. code-block::

  Img := new TImage(300, 150);
  Img.Fill(Colors.WHITE);
  Img.Canvas.DrawColor := Colors.BLACK;
  Img.Canvas.FontAntialiasing := True;

  Img.Canvas.FontSize := 20;
  Img.Canvas.DrawText('Normal', [10, 10]);

  Img.Canvas.FontBold := True;
  Img.Canvas.DrawText('Bold', [110, 10]);

  Img.Canvas.FontItalic := True;
  Img.Canvas.FontUnderline := True;
  Img.Canvas.DrawText('Everything', [180, 10]);

  // In the middle of a box
  Img.Canvas.DrawBox([10, 50, 290, 140]);
  Img.Canvas.DrawText('Centered', [10, 50, 290, 140], [ECanvasTextAlign.CENTER]);

.. image:: ../../images/image_drawing_text.png

:code:`DrawTextLines` draws a :code:`TStringArray`, each string on its own line.

:code:`TCanvas.Fonts` has the name of every font.

----

Images
""""""

:code:`DrawImage` draws another image. :code:`DrawAlpha` works here too.

.. code-block::

  Img.Canvas.DrawImage(OtherImg, [10, 10]);

:code:`DrawHeatmap` draws a :code:`TSingleMatrix` as colors. Its values must be from 0 to 1.

----

Restoring the options
"""""""""""""""""""""

:code:`State` is all of the options together, so they can be put back after changing some.

.. code-block::

  var
    Before: TCanvasState;
  begin
    Before := Img.Canvas.State;
    Img.Canvas.DrawColor := Colors.RED;
    Img.Canvas.DrawFilled := True;
    // draw something
    Img.Canvas.State := Before;
  end;
