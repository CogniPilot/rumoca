within RumPakStd.Entities.Hobie16.Surrogate;
package Trained "Checkpoint schema shared by the motion and panel predictors"
  constant String path="modelica://RumPakStd/Entities/Hobie16/Resources/Weights.mat";
  constant String teacher="f25d07bc2abf6d7206f4078feabef61763503af6bec2a35aaf33507e8588bdc1"
    "SHA-256 of the prepared teacher session";
  constant Real step(unit="s")=1/60;
  constant Integer motionWidth=96;
  constant Integer panelWidth=96;
  constant Integer mainCount=24;
  constant Integer jibCount=16;
  constant Integer supportCount=10;
  constant Integer panelOutputs=mainCount+jibCount+supportCount+95;

  // The ModelicaIO declaration keeps standalone replay independent of the MSL.
  // Rumoca resolves the resource and folds each matrix when preparing the model.
  impure function readRealMatrix "Read a named MAT v4 matrix at translation"
    input String fileName;
    input String matrixName;
    input Integer nrow;
    input Integer ncol;
    input Boolean verboseRead=false;
    output Real matrix[nrow,ncol];
  external "C" ModelicaIO_readRealMatrix(fileName, matrixName, matrix,
    size(matrix,1), size(matrix,2), verboseRead)
    annotation(Library={"ModelicaIO", "ModelicaMatIO", "zlib"});
  end readRealMatrix;

  record Scaling "Normalization of the 79 boat, weather and command inputs"
    parameter Real scale[79,1]=readRealMatrix(path,"scale",79,1);
    parameter Real offset[79,1]=readRealMatrix(path,"offset",79,1);
  end Scaling;

  record Dynamics "Recurrent step and residual weights used by every boat"
    parameter Real carry[24,1]=readRealMatrix(path,"carry",24,1);
    parameter Real delta[24,1]=readRealMatrix(path,"delta",24,1);
    parameter Real low[28,1]=readRealMatrix(path,"low",28,1);
    parameter Real high[28,1]=readRealMatrix(path,"high",28,1);
    parameter Real motionA[motionWidth,95]=readRealMatrix(path,"motionA",motionWidth,95);
    parameter Real motionBiasA[motionWidth,1]=readRealMatrix(path,"motionBiasA",motionWidth,1);
    parameter Real motionB[motionWidth,motionWidth]=readRealMatrix(path,"motionB",motionWidth,motionWidth);
    parameter Real motionBiasB[motionWidth,1]=readRealMatrix(path,"motionBiasB",motionWidth,1);
    parameter Real motionC[40,motionWidth]=readRealMatrix(path,"motionC",40,motionWidth);
    parameter Real motionBiasC[40,1]=readRealMatrix(path,"motionBiasC",40,1);
    parameter Real residual[24,79]=readRealMatrix(path,"residual",24,79);
  end Dynamics;

  record Geometry "Display network and shape bases for the detailed rig"
    parameter Real panelA[panelWidth,79]=readRealMatrix(path,"panelA",panelWidth,79);
    parameter Real panelBiasA[panelWidth,1]=readRealMatrix(path,"panelBiasA",panelWidth,1);
    parameter Real panelB[panelWidth,panelWidth]=readRealMatrix(path,"panelB",panelWidth,panelWidth);
    parameter Real panelBiasB[panelWidth,1]=readRealMatrix(path,"panelBiasB",panelWidth,1);
    parameter Real panelC[panelOutputs,panelWidth]=readRealMatrix(path,"panelC",panelOutputs,panelWidth);
    parameter Real panelBiasC[panelOutputs,1]=readRealMatrix(path,"panelBiasC",panelOutputs,1);
    parameter Real mainShape[120,mainCount]=readRealMatrix(path,"mainShape",120,mainCount);
    parameter Real mainMean[120,1]=readRealMatrix(path,"mainMean",120,1);
    parameter Real jibShape[72,jibCount]=readRealMatrix(path,"jibShape",72,jibCount);
    parameter Real jibMean[72,1]=readRealMatrix(path,"jibMean",72,1);
    parameter Real supportShape[63,supportCount]=readRealMatrix(path,"supportShape",63,supportCount);
    parameter Real supportMean[63,1]=readRealMatrix(path,"supportMean",63,1);
    parameter Real loadScale[95,1]=readRealMatrix(path,"loadScale",95,1);
  end Geometry;
  annotation(Documentation(info="<html>
<p>The predictors require named matrices from the MAT v4 checkpoint. Both hidden widths are
96. The panel output includes 24 main, 16 jib and 10 support values plus 95 additional
entries. Check matrix dimensions before substituting weights.</p>
</html>"));
end Trained;
