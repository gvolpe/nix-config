import QtQuick
import Quickshell
import qs.Common
import qs.Services
import qs.Widgets
import qs.Modules.Plugins
import qs.Modules.DBar.Widgets as BarWidgets
import qs.DCommon.Widgets

PluginComponent {
    id: root

    layerNamespacePlugin: "now-playing"
    readonly property bool playerAvailable: MprisController.activePlayer !== null
    readonly property string coverArtUrl: root.playerAvailable && TrackArtService.artReadyFor(MprisController.activePlayer) ? TrackArtService.resolvedArtUrl : ""
    pillText: [MprisController.stableArtist, MprisController.stableTitle].filter(part => part).join(" — ")
    pillClickAction: () => Quickshell.execDetached(["dms", "ipc", "call", "dash", "toggle", "media"])

    Component.onCompleted: root.setVisibilityOverride(root.playerAvailable)
    onPlayerAvailableChanged: root.setVisibilityOverride(root.playerAvailable)

    horizontalBarPill: Component {
        Row {
            spacing: Theme.spacingS

            MediaArtwork {
                width: root.iconSizeLarge
                height: width
                anchors.verticalCenter: parent.verticalCenter
                artUrl: root.coverArtUrl
                cornerRadius: Theme.cornerRadiusXS
            }

            BarWidgets.AudioVisualization {
                anchors.verticalCenter: parent.verticalCenter
                enabled: root.surfaceLive
                height: root.iconSizeLarge
                maxBarHeight: Math.max(3, height - 2)
                idleIconName: "graphic_eq"
            }

            StyledText {
                id: label
                width: Math.min(implicitWidth, 480)
                anchors.verticalCenter: parent.verticalCenter
                text: root.pillText
                textFormat: Text.PlainText
                elide: Text.ElideRight
                font.pixelSize: root.textSize
                color: root.pillTextColor
            }
        }
    }
}
