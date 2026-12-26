// Policies for a photo-sharing application
@id("view-public")
permit (
    principal,
    action == Action::"viewPhoto",
    resource
);

@id("edit-own")
permit (
    principal is User,
    action in [Action::"editPhoto", Action::"deletePhoto"],
    resource is Photo
)
when {
    resource.owner == principal
};

forbid (
    principal,
    action == Action::"editPhoto",
    resource
)
unless {
    principal in resource.account.admins &&
    resource.account.isActive
};

permit (
    principal == ?principal,
    action == Action::"viewPhoto",
    resource in ?resource
)
when {
    principal.age >= 18 || resource.public == true
};

permit (
    principal is User::Group,
    action,
    resource is Album
)
when {
    principal has department &&
    principal.department like "*-photo-*" &&
    resource.tagCount > 0
};
