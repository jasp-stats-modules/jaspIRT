import QtQuick
import JASP.Module

Description
{
	name		: "jaspIRT"
	title		: qsTr("jaspIRT")
	description	: qsTr("Item Response Theory and Rasch Analysis")
	version		: "0.1"
	author		: "JASP Team"
	maintainer	: "JASP Team <info@jasp-stats.org>"
	website		: "https://jasp-stats.org"
	license		: "GPL (>= 2)"
	icon        : "fig_jaspIRT.png" // Located in /inst/icons/
	preloadData: true
	requiresData: true


		GroupTitle
	{
	  title: qsTr("IRT Analysis")
	}

	Analysis
	{
	  title: qsTr("Unidimensional IRT")
	  func: "raschAnalysis"
	  qml: "Rasch.qml"
	  menu: qsTr("Unidimensional IRT")
	  requiresData: false
	}




}
