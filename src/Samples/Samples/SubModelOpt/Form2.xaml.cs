namespace Elmish.Uno.Samples.SubModelOpt;

using System.Diagnostics.CodeAnalysis;

using Microsoft.UI.Xaml.Controls;

#pragma warning disable CA1010 // Generic interface should also be implemented
[SuppressMessage("Maintainability", "CA1501:Avoid excessive inheritance", Justification = "A user control inherits the deep hierarchy of the UI framework")]
public partial class Form2 : UserControl
{
    public Form2()
    {
        InitializeComponent();
    }
}
#pragma warning restore CA1010 // Generic interface should also be implemented

