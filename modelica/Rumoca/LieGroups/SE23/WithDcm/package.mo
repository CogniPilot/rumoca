within Rumoca.LieGroups.SE23;
package WithDcm
  extends LieGroups.SE23.Generic(
    redeclare package Rotation = LieGroups.SO3.Representations.Dcm);
end WithDcm;
