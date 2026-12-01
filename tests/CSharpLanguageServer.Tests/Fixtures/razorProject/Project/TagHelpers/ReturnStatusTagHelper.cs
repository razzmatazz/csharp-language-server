using System;
using Microsoft.AspNetCore.Razor.TagHelpers;

namespace Project.TagHelpers;

public enum ReturnStatus
{
    Draft,
    Approved
}

[HtmlTargetElement(Attributes = "return-status")]
public class ReturnStatusTagHelper : TagHelper
{
    [HtmlAttributeName("return-status")]
    public ReturnStatus? Status { get; set; }

    [HtmlAttributeName("return-delay")]
    public TimeSpan Delay { get; set; }
}
