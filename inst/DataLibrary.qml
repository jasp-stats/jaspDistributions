import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("Distributions")
		description:	qsTr("Synthetic data set of variables generated from various probability distributions. <br><br> The example JASP file demonstrates the Normal distribution. <br><br> <i>Fictional data created by JASP Team.</i>")
		path:			"examples/Normal distribution.jasp"
		dataFile:		"examples/Distributions.csv"
	}
}
